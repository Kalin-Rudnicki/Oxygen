package websocketTesting

import java.nio.charset.StandardCharsets
import zio.*
import zio.http.{ChannelEvent, WebSocketChannelEvent, WebSocketFrame}
import zio.http.ChannelEvent.UserEvent
import zio.stream.*

sealed trait TmpEvent[+A]
object TmpEvent {

  sealed trait NonData extends TmpEvent[Nothing]
  // TODO (KR) : add other levels of nesting for "tiers of likelihood you care"

  case object Registered extends TmpEvent.NonData
  case object HandshakeComplete extends TmpEvent.NonData
  case object HandshakeTimeout extends TmpEvent.NonData
  final case class Data[+A](value: A) extends TmpEvent[A]
  case object Ping extends TmpEvent.NonData
  case object Pong extends TmpEvent.NonData
  final case class Close(status: WebSocketCloseStatus, reason: Option[String]) extends TmpEvent.NonData
  final case class ExceptionCaught(cause: Throwable) extends TmpEvent.NonData
  case object Unregistered extends TmpEvent.NonData

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Data Types
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  sealed trait RawData
  object RawData {
    final case class Text(text: String, isFinal: Boolean) extends RawData
    final case class Binary(bytes: Chunk[Byte], isFinal: Boolean) extends RawData
    final case class Continuation(bytes: Chunk[Byte], isFinal: Boolean) extends RawData
  }

  sealed trait RichData {

    def toConst: UIO[RichData.Const]

  }
  object RichData {

    sealed trait Const extends RichData
    sealed trait Stream extends RichData

    final case class ConstText(text: String) extends RichData.Const {
      override def toConst: UIO[RichData.ConstText] = ZIO.succeed { this }
    }

    final case class ConstBinary(bytes: Chunk[Byte]) extends RichData.Const {
      override def toConst: UIO[RichData.ConstBinary] = ZIO.succeed { this }
    }

    /**
      * A fragmented text message, delivered as its parts arrive. Backed by a queue that `convert2` feeds;
      * `None` marks the end of the message. Consume-once: the parts are taken from the queue.
      */
    final class TextStream private[TmpEvent] (
        queue: Queue[Option[String]],
        // FIX-PRE-MERGE (KR) : mutex / consume-once guard
    ) extends RichData.Stream {

      def stream: UStream[String] =
        ZStream.repeatZIOOption { queue.take.flatMap { ZIO.fromOption(_) } }

      override def toConst: UIO[RichData.ConstText] =
        stream.runCollect.map { parts => RichData.ConstText(parts.mkString) }

    }

    /** A fragmented binary message, delivered as its parts arrive. Same shape as [[TextStream]]. */
    final class BinaryStream private[TmpEvent] (
        queue: Queue[Option[Chunk[Byte]]],
        // FIX-PRE-MERGE (KR) : mutex / consume-once guard
    ) extends RichData.Stream {

      def stream: UStream[Chunk[Byte]] =
        ZStream.repeatZIOOption { queue.take.flatMap { ZIO.fromOption(_) } }

      override def toConst: UIO[RichData.ConstBinary] =
        stream.runCollect.map { parts => RichData.ConstBinary(parts.flatten) }

    }

  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Transforms
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  // TODO (KR) : add some type magic to be able to operate on sub-types of `TmpEvent`
  // TODO (KR) : probably use ZPipeline

  // =====| convert1 : zio-http event -> TmpEvent[RawData] (pure, total, exhaustive) |=====

  extension [R, E](self: ZStream[R, E, WebSocketChannelEvent])
    def convert1: ZStream[R, E, TmpEvent[TmpEvent.RawData]] =
      self.map(fromChannelEvent)

  private def fromChannelEvent(event: WebSocketChannelEvent): TmpEvent[RawData] =
    event match
      case ChannelEvent.Registered                                      => Registered
      case ChannelEvent.UserEventTriggered(UserEvent.HandshakeComplete) => HandshakeComplete
      case ChannelEvent.UserEventTriggered(UserEvent.HandshakeTimeout)  => HandshakeTimeout
      case ChannelEvent.Read(frame)                                     => fromFrame(frame)
      case ChannelEvent.ExceptionCaught(cause)                          => ExceptionCaught(cause)
      case ChannelEvent.Unregistered                                    => Unregistered

  // type patterns for Text/Binary/Continuation: their custom Option-returning `unapply`s can't prove exhaustivity
  private def fromFrame(frame: WebSocketFrame): TmpEvent[RawData] =
    frame match
      case text: WebSocketFrame.Text                 => Data(RawData.Text(text.text, text.isFinal))
      case binary: WebSocketFrame.Binary             => Data(RawData.Binary(binary.bytes, binary.isFinal))
      case continuation: WebSocketFrame.Continuation => Data(RawData.Continuation(continuation.buffer, continuation.isFinal))
      case WebSocketFrame.Ping                       => Ping
      case WebSocketFrame.Pong                       => Pong
      case WebSocketFrame.Close(code, reason)        => fromClose(code, reason)

  /** A peer may send an out-of-range close code; `E` can't change here, so that protocol violation becomes an event. */
  private def fromClose(code: Int, reason: Option[String]): TmpEvent[RawData] =
    WebSocketCloseStatus.fromCode(code) match
      case Some(status) => Close(status, reason.filter(_.nonEmpty)) // Netty encodes a missing reason as "" on the wire
      case None         => ExceptionCaught(WsError.InvalidCloseCode(code))

  // =====| convert2 : reassemble frames into messages (stateful) |=====

  /** The fragmented message currently in progress, if any. */
  private enum Open {
    case Idle
    case Text(queue: Queue[Option[String]])
    case Binary(queue: Queue[Option[Chunk[Byte]]])
  }

  extension [R, E](self: ZStream[R, E, TmpEvent[TmpEvent.RawData]])
    def convert2: ZStream[R, E, TmpEvent[TmpEvent.RichData]] =
      ZStream.unwrap {
        Ref.make[Open](Open.Idle).map { open => self.mapConcatZIO { event => enrich(open, event) } }
      }

  private def enrich(open: Ref[Open], event: TmpEvent[RawData]): UIO[Chunk[TmpEvent[RichData]]] =
    event match
      case Data(RawData.Text(text, isFinal))                      => onMessageStart(open, isFinal, RichData.ConstText(text), openText(text))
      case Data(RawData.Binary(bytes, isFinal))                   => onMessageStart(open, isFinal, RichData.ConstBinary(bytes), openBinary(bytes))
      case Data(RawData.Continuation(bytes, isFinal))             => onContinuation(open, bytes, isFinal)
      case nonData: (Close | ExceptionCaught | Unregistered.type) =>
        // the connection is ending: an open fragmented message can never complete, so end its stream
        // (otherwise a consumer's `toConst` would wait forever) and pass the event through
        endOpen(open).as(Chunk.single(nonData))
      case nonData: (Registered.type | HandshakeComplete.type | HandshakeTimeout.type | Ping.type | Pong.type) =>
        ZIO.succeed(Chunk.single(nonData))

  /** A new Text/Binary frame: a whole message if final, else it opens a fragmented one. Either way it supersedes any message left open (a protocol violation). */
  private def onMessageStart(open: Ref[Open], isFinal: Boolean, const: => RichData.Const, start: UIO[(Open, RichData.Stream)]): UIO[Chunk[TmpEvent[RichData]]] =
    endOpen(open) *> {
      if isFinal then ZIO.succeed(Chunk.single(Data(const)))
      else start.flatMap { (state, stream) => open.set(state).as(Chunk.single(Data(stream))) }
    }

  private def openText(first: String): UIO[(Open, RichData.Stream)] =
    Queue.unbounded[Option[String]].flatMap { queue => queue.offer(Some(first)).as((Open.Text(queue), new RichData.TextStream(queue))) }

  private def openBinary(first: Chunk[Byte]): UIO[(Open, RichData.Stream)] =
    Queue.unbounded[Option[Chunk[Byte]]].flatMap { queue => queue.offer(Some(first)).as((Open.Binary(queue), new RichData.BinaryStream(queue))) }

  /** Continuations feed the open message and emit nothing downstream; the final one ends it. Without an open message they are a protocol violation. */
  private def onContinuation(open: Ref[Open], bytes: Chunk[Byte], isFinal: Boolean): UIO[Chunk[TmpEvent[RichData]]] =
    open.get.flatMap {
      // a text fragment need not end on a UTF-8 boundary (only the whole message must be valid UTF-8): decoding per chunk can split a multi-byte char
      case Open.Text(queue)   => queue.offer(Some(new String(bytes.toArray, StandardCharsets.UTF_8))) *> endIfFinal(open, queue, isFinal).as(Chunk.empty)
      case Open.Binary(queue) => queue.offer(Some(bytes)) *> endIfFinal(open, queue, isFinal).as(Chunk.empty)
      case Open.Idle          => ZIO.succeed(Chunk.single(ExceptionCaught(WsError.UnexpectedContinuation)))
    }

  private def endIfFinal[A](open: Ref[Open], queue: Queue[Option[A]], isFinal: Boolean): UIO[Unit] =
    ZIO.when(isFinal) { queue.offer(None) *> open.set(Open.Idle) }.unit

  /** Ends whatever message is open (if any) by signalling its stream's end, and resets the state. */
  private def endOpen(open: Ref[Open]): UIO[Unit] =
    open.getAndSet(Open.Idle).flatMap {
      case Open.Text(queue)   => queue.offer(None).unit
      case Open.Binary(queue) => queue.offer(None).unit
      case Open.Idle          => ZIO.unit
    }

  // =====| convert3 : collect streams into consts |=====

  extension [R, E](self: ZStream[R, E, TmpEvent[TmpEvent.RichData]])
    def convert3: ZStream[R, E, TmpEvent[TmpEvent.RichData.Const]] =
      self.mapZIO {
        case Data(data)       => data.toConst.map(Data(_))
        case nonData: NonData => ZIO.succeed { nonData }
      }

}
