package oxygen.http.websocket

import java.nio.charset.StandardCharsets
import zio.*
import zio.http.{ChannelEvent, WebSocketChannel, WebSocketChannelEvent, WebSocketFrame}
import zio.http.ChannelEvent.UserEvent
import zio.stream.*

/**
  * A typed mirror of zio-http's `WebSocketChannelEvent`, with the data payload lifted into a type parameter so
  * the same event ADT can carry raw frames ([[WebSocketEvent.RawData]]), whole messages ([[WebSocketEvent.RichData]]) or
  * collected messages ([[WebSocketEvent.RichData.Const]]) as it moves through `convert1` / `convert2` / `convert3`.
  *
  * The lifecycle events come from TWO layers, interleaved — Netty's channel lifecycle and the WebSocket
  * protocol's — which is why there are four bookends rather than two. Observed order, on every connection:
  *
  * {{{
  *   Registered → HandshakeComplete → …Data / Ping / Pong… → [Close] → Unregistered
  *      ▲              ▲                                        ▲            ▲
  *    Netty         protocol                                protocol       Netty
  *   "wired"         "open"                                "goodbye"       "gone"
  * }}}
  *
  *   - `Registered` ↔ `Unregistered` bookend the TRANSPORT (the Netty channel). `Registered` = the handler is
  *     attached and TCP is up, but the connection is still plain HTTP — no frames yet. `Unregistered` = the
  *     channel is gone: the ONE authoritative "it's over", fired exactly once however the connection ended
  *     (graceful close by either side, our own shutdown, a reset, a dead peer, an exception). Carries no reason.
  *   - `HandshakeComplete` ↔ `Close` bookend the PROTOCOL conversation. `HandshakeComplete` = the HTTP Upgrade
  *     finished (101 Switching Protocols exchanged); frames may flow — gate sends on THIS, not on `Registered`.
  *     `Close` = the peer sent a Close control frame: the START of the closing handshake (code + reason), not
  *     the end of the connection — TCP is still open when it arrives, and `Unregistered` still follows. It is
  *     OPTIONAL: only the receiving side sees it (the side that shut down closed TCP first), a dead peer never
  *     sends one (hence the synthesized 1006 `AbnormalClosure`), and it is only forwarded with `forwardCloseFrames`.
  *   - `ExceptionCaught` sits in between as "something broke"; `Unregistered` still follows it.
  *   - `HandshakeTimeout` is `HandshakeComplete`'s failure sibling: the Upgrade never finished in time.
  */
sealed trait WebSocketEvent[+A]
object WebSocketEvent {

  /**
    * An event narrowed to a chosen non-data tier, or data. A union rather than an `Either`: both halves are
    * already `WebSocketEvent`s, so `DataOr[ND, A] <: WebSocketEvent[A]` — a refined stream is still an event stream, no
    * wrapping, and a `match` over it is exhaustivity-checked.
    */
  type DataOr[+ND <: WebSocketEvent.NonData, +A] = ND | WebSocketEvent.Data[A]

  /** Every event that carries no payload — the lifecycle and control events. `WebSocketEvent[Nothing]`, so it fits any data tier. */
  sealed trait NonData extends WebSocketEvent[Nothing]

  /** The WebSocket-protocol layer: the handshake, control frames, and the peer's Close. What an app usually cares about. */
  sealed trait ProtocolNonData extends WebSocketEvent.NonData

  /** The transport (Netty channel) layer: the socket coming and going, and pipeline failures. Plumbing. */
  sealed trait TransportNonData extends WebSocketEvent.NonData

  /** Netty: handler attached, TCP up, still plain HTTP — frames can't flow yet. Opens the transport. */
  case object Registered extends WebSocketEvent.TransportNonData

  /** Protocol: the HTTP Upgrade finished (101 Switching Protocols) — frames may flow from here; gate sends on this. */
  case object HandshakeComplete extends WebSocketEvent.ProtocolNonData

  /** Protocol: the Upgrade never completed in time; the connect fails. */
  case object HandshakeTimeout extends WebSocketEvent.ProtocolNonData

  /** A payload event; `A` is the data tier (raw frame → whole message → collected message). */
  final case class Data[+A](value: A) extends WebSocketEvent[A]

  /** Control frame from the peer — rarely seen by the app: Netty answers pings itself and does not forward them. */
  case object Ping extends WebSocketEvent.ProtocolNonData

  /** Control frame from the peer, forwarded only with `forwardPongFrames`. */
  case object Pong extends WebSocketEvent.ProtocolNonData

  /** Protocol: the peer sent a Close frame — the START of the closing handshake (code + reason); TCP is still open. Absent when the peer just vanished. */
  final case class Close(status: WebSocketCloseStatus, reason: Option[String]) extends WebSocketEvent.ProtocolNonData

  /** Netty reported a failure on the channel; `Unregistered` still follows. */
  final case class ExceptionCaught(cause: Throwable) extends WebSocketEvent.TransportNonData

  /** Netty: the channel is gone — the ONE authoritative, always-fired "it's over". Closes the transport. */
  case object Unregistered extends WebSocketEvent.TransportNonData

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Data Types
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /** Tier 1: a single frame exactly as it came off the wire, `isFinal` included — one message may span several. */
  sealed trait RawData
  object RawData {

    /** A text frame: a whole message if `isFinal`, else the first fragment of one. */
    final case class Text(text: String, isFinal: Boolean) extends RawData

    /** A binary frame: a whole message if `isFinal`, else the first fragment of one. */
    final case class Binary(bytes: Chunk[Byte], isFinal: Boolean) extends RawData

    /** A further fragment of the message opened by a non-final `Text`/`Binary`; the `isFinal` one completes it. */
    final case class Continuation(bytes: Chunk[Byte], isFinal: Boolean) extends RawData

  }

  /** Tier 2: a whole message — either already complete (`Const`) or still arriving (`Stream`). */
  sealed trait RichData {

    def toConst: UIO[RichData.Const]

  }
  object RichData {

    /** A complete message, every byte in hand. */
    sealed trait Const extends RichData

    /** A fragmented message still arriving, readable as its parts land; `toConst` waits for the rest. */
    sealed trait Stream extends RichData

    /** A complete text message. */
    final case class ConstText(text: String) extends RichData.Const {
      override def toConst: UIO[RichData.ConstText] = ZIO.succeed { this }
    }

    /** A complete binary message. */
    final case class ConstBinary(bytes: Chunk[Byte]) extends RichData.Const {
      override def toConst: UIO[RichData.ConstBinary] = ZIO.succeed { this }
    }

    /**
      * A fragmented text message, delivered as its parts arrive. Backed by a queue of the raw BYTES that
      * `convert2` feeds (`None` marks the end): a text fragment need not end on a UTF-8 boundary — only the
      * whole message must be valid UTF-8 — so `toConst` decodes once, and `stream` decodes through a
      * stateful decoder that carries split characters across parts. Consume-once: the parts are taken.
      */
    final class TextStream private[websocket] (
        private[websocket] val bytes: UStream[Chunk[Byte]],
        // TODO (KR) : mutex / consume-once guard
    ) extends RichData.Stream {

      // malformed UTF-8 in a text message is a protocol violation (1007); surfacing it as a typed failure is a follow-up
      def stream: UStream[String] =
        bytes.flattenChunks.via(ZPipeline.utf8Decode).orDie.filter(_.nonEmpty) // the decoder flushes an empty string at the end

      override def toConst: UIO[RichData.ConstText] =
        bytes.runCollect.map { parts => RichData.ConstText(new String(parts.flatten.toArray, StandardCharsets.UTF_8)) }

    }
    object TextStream {

      /** An outgoing fragmented text message: each element is sent as one (whole-string, so UTF-8-safe) fragment. */
      def fromStrings(parts: UStream[String]): TextStream =
        new TextStream(parts.map { part => Chunk.fromArray(part.getBytes(StandardCharsets.UTF_8)) })

    }

    /** A fragmented binary message, delivered as its parts arrive. Same shape as [[TextStream]]. */
    final class BinaryStream private[websocket] (
        private[websocket] val bytes: UStream[Chunk[Byte]],
        // TODO (KR) : mutex / consume-once guard
    ) extends RichData.Stream {

      def stream: UStream[Chunk[Byte]] =
        bytes

      override def toConst: UIO[RichData.ConstBinary] =
        stream.runCollect.map { parts => RichData.ConstBinary(parts.flatten) }

    }
    object BinaryStream {

      /** An outgoing fragmented binary message: each chunk is sent as one fragment. */
      def fromBytes(parts: UStream[Byte]): BinaryStream =
        new BinaryStream(parts.chunks)

    }

  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      From a channel
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /** The transport's terminal events — the same two that end zio-http's own `receiveAll`. */
  private def isTerminal(event: WebSocketChannelEvent): Boolean =
    event match
      case ChannelEvent.Unregistered | ChannelEvent.ExceptionCaught(_)                         => true
      case ChannelEvent.Registered | ChannelEvent.Read(_) | ChannelEvent.UserEventTriggered(_) => false

  /** The channel's events as a stream, ending (inclusive) at the transport's terminal event — the stream form of `receiveAll`. */
  def rawEvents(channel: WebSocketChannel): ZStream[Any, Throwable, WebSocketChannelEvent] =
    ZStream.repeatZIO(channel.receive).takeUntil(isTerminal)

  /** The channel's events as typed, reassembled messages — a fragmented message arrives as a `Stream` while it is still in flight: `rawEvents.convert1.convert2`. */
  def richEvents(channel: WebSocketChannel): ZStream[Any, Throwable, WebSocketEvent[RichData]] =
    rawEvents(channel).convert1.convert2

  /** The channel's events as typed, reassembled, collected messages: `rawEvents.convert1.convert2.convert3`. */
  def events(channel: WebSocketChannel): ZStream[Any, Throwable, WebSocketEvent[RichData.Const]] =
    richEvents(channel).convert3

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Transforms
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  // TODO (KR) : add some type magic to be able to operate on sub-types of `WebSocketEvent`
  // TODO (KR) : probably use ZPipeline

  // =====| convert1 : zio-http event -> WebSocketEvent[RawData] (pure, total, exhaustive) |=====

  extension [R, E](self: ZStream[R, E, WebSocketChannelEvent])
    def convert1: ZStream[R, E, WebSocketEvent[WebSocketEvent.RawData]] =
      self.map(fromChannelEvent)

  private def fromChannelEvent(event: WebSocketChannelEvent): WebSocketEvent[RawData] =
    event match
      case ChannelEvent.Registered                                      => Registered
      case ChannelEvent.UserEventTriggered(UserEvent.HandshakeComplete) => HandshakeComplete
      case ChannelEvent.UserEventTriggered(UserEvent.HandshakeTimeout)  => HandshakeTimeout
      case ChannelEvent.Read(frame)                                     => fromFrame(frame)
      case ChannelEvent.ExceptionCaught(cause)                          => ExceptionCaught(cause)
      case ChannelEvent.Unregistered                                    => Unregistered

  // type patterns for Text/Binary/Continuation: their custom Option-returning `unapply`s can't prove exhaustivity
  private def fromFrame(frame: WebSocketFrame): WebSocketEvent[RawData] =
    frame match
      case text: WebSocketFrame.Text                 => Data(RawData.Text(text.text, text.isFinal))
      case binary: WebSocketFrame.Binary             => Data(RawData.Binary(binary.bytes, binary.isFinal))
      case continuation: WebSocketFrame.Continuation => Data(RawData.Continuation(continuation.buffer, continuation.isFinal))
      case WebSocketFrame.Ping                       => Ping
      case WebSocketFrame.Pong                       => Pong
      case WebSocketFrame.Close(code, reason)        => fromClose(code, reason)

  /** A peer may send an out-of-range close code; `E` can't change here, so that protocol violation becomes an event. */
  private def fromClose(code: Int, reason: Option[String]): WebSocketEvent[RawData] =
    WebSocketCloseStatus.fromCode(code) match
      case Some(status) => Close(status, reason.filter(_.nonEmpty)) // Netty encodes a missing reason as "" on the wire
      case None         => ExceptionCaught(WebSocketError.InvalidCloseCode(code))

  // =====| convert2 : reassemble frames into messages (stateful) |=====

  /** The fragmented message currently in progress, if any. */
  private enum Open {
    case Idle
    case Text(queue: Queue[Option[Chunk[Byte]]])
    case Binary(queue: Queue[Option[Chunk[Byte]]])
  }

  extension [R, E](self: ZStream[R, E, WebSocketEvent[WebSocketEvent.RawData]])
    def convert2: ZStream[R, E, WebSocketEvent[WebSocketEvent.RichData]] =
      ZStream.unwrap {
        Ref.make[Open](Open.Idle).map { open => self.mapConcatZIO { event => enrich(open, event) } }
      }

  private def enrich(open: Ref[Open], event: WebSocketEvent[RawData]): UIO[Chunk[WebSocketEvent[RichData]]] =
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
  private def onMessageStart(open: Ref[Open], isFinal: Boolean, const: => RichData.Const, start: UIO[(Open, RichData.Stream)]): UIO[Chunk[WebSocketEvent[RichData]]] =
    endOpen(open) *> {
      if isFinal then ZIO.succeed(Chunk.single(Data(const)))
      else start.flatMap { (state, stream) => open.set(state).as(Chunk.single(Data(stream))) }
    }

  private def drain(queue: Queue[Option[Chunk[Byte]]]): UStream[Chunk[Byte]] =
    ZStream.repeatZIOOption { queue.take.flatMap { ZIO.fromOption(_) } }

  /** Empty fragments are legal on the wire (a stream is opened with one) but carry nothing: they never become a part. */
  private def offerPart(queue: Queue[Option[Chunk[Byte]]], bytes: Chunk[Byte]): UIO[Unit] =
    ZIO.when(bytes.nonEmpty) { queue.offer(Some(bytes)) }.unit

  private def openText(first: String): UIO[(Open, RichData.Stream)] =
    Queue.unbounded[Option[Chunk[Byte]]].flatMap { queue =>
      offerPart(queue, Chunk.fromArray(first.getBytes(StandardCharsets.UTF_8))).as((Open.Text(queue), new RichData.TextStream(drain(queue))))
    }

  private def openBinary(first: Chunk[Byte]): UIO[(Open, RichData.Stream)] =
    Queue.unbounded[Option[Chunk[Byte]]].flatMap { queue => offerPart(queue, first).as((Open.Binary(queue), new RichData.BinaryStream(drain(queue)))) }

  /** Continuations feed the open message and emit nothing downstream; the final one ends it. Without an open message they are a protocol violation. */
  private def onContinuation(open: Ref[Open], bytes: Chunk[Byte], isFinal: Boolean): UIO[Chunk[WebSocketEvent[RichData]]] =
    open.get.flatMap {
      case Open.Text(queue)   => offerPart(queue, bytes) *> endIfFinal(open, queue, isFinal).as(Chunk.empty)
      case Open.Binary(queue) => offerPart(queue, bytes) *> endIfFinal(open, queue, isFinal).as(Chunk.empty)
      case Open.Idle          => ZIO.succeed(Chunk.single(ExceptionCaught(WebSocketError.UnexpectedContinuation)))
    }

  private def endIfFinal(open: Ref[Open], queue: Queue[Option[Chunk[Byte]]], isFinal: Boolean): UIO[Unit] =
    ZIO.when(isFinal) { queue.offer(None) *> open.set(Open.Idle) }.unit

  /** Ends whatever message is open (if any) by signalling its stream's end, and resets the state. */
  private def endOpen(open: Ref[Open]): UIO[Unit] =
    open.getAndSet(Open.Idle).flatMap {
      case Open.Text(queue)   => queue.offer(None).unit
      case Open.Binary(queue) => queue.offer(None).unit
      case Open.Idle          => ZIO.unit
    }

  // =====| convert3 : collect streams into consts |=====

  /**
    * The `buffer` is load-bearing: `convert2` emits a `Stream` message as soon as its first fragment arrives,
    * and that stream only ends when `convert2` sees the final continuation — a LATER upstream element. Without
    * decoupling, this stage blocking in `toConst` would stop the puller from ever reaching it: deadlock
    * (observed on the fragmented `firehose` message). `buffer` runs the upstream in its own fiber, so the puller
    * keeps advancing while `toConst` waits — sequential effects, order preserved, no parallelism. The bound is
    * safe: continuation frames emit nothing downstream, so only control frames interleaved mid-message
    * (`Ping`/`Pong`/`Close`, which the RFC permits) consume capacity.
    */
  extension [R, E](self: ZStream[R, E, WebSocketEvent[WebSocketEvent.RichData]])
    def convert3: ZStream[R, E, WebSocketEvent[WebSocketEvent.RichData.Const]] =
      self.buffer(16).mapZIO {
        case Data(data)       => data.toConst.map(Data(_))
        case nonData: NonData => ZIO.succeed { nonData }
      }

}
