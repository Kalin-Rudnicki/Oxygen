package websocketTesting

import java.nio.charset.StandardCharsets
import zio.*
import zio.http.*
import zio.http.ChannelEvent.{ExceptionCaught, Read, Registered, Unregistered, UserEvent, UserEventTriggered}
import zio.stream.*

/**
  * Client-side typed websocket hub: `send`/`receive` callable as ordinary methods OUTSIDE the zio-http handler
  * (the "escape the handler" shape), with a `close` that must not deadlock.
  *
  * How the escape works — deliberately different from the old `RawWebSocket_Legacy` attempt:
  *   - the handler hands the live [[WebSocketChannel]] out through a Promise, then keeps itself alive by
  *     running `channel.receiveAll` as its main loop. That loop ends by itself on `Unregistered`, so nothing
  *     is ever parked on a "done" promise and nothing needs interrupting in a particular order;
  *   - `send*` write straight to the channel (safe from any fiber);
  *   - the handler feeds every inbound message into a queue that `receive*` drain, and appends a `Closed`
  *     sentinel when the channel goes away. The sentinel is re-offered by whoever consumes it, so NO
  *     `receive` can ever block forever after the connection closes (a deadlock vector);
  *   - `close` = send our own Close frame (so the code is ours, not Netty's default `1000/"Bye"`) +
  *     `channel.shutdown` + await the `Unregistered`-fed promise under a timeout. Idempotent. A scope
  *     finalizer calls it if the user didn't.
  *
  * The handler matches EVERY `ChannelEvent` and `WebSocketFrame` case explicitly (no catch-all), so a new
  * case in zio-http is a compile error here, not a silently dropped event. Fragmented text messages (a
  * non-final `Text` followed by `Continuation`s) are reassembled; binary is a typed failure (text-only codec).
  */
final class WebSocketHub[Send, Receive] private (
    channel: WebSocketChannel,
    inbound: Queue[WebSocketHub.Inbound[Receive]],
    closed: Promise[Nothing, WebSocketHub.CloseInfo],
    closeRequested: Ref[Boolean],
    config: WebSocketHub.Config,
)(using sendCodec: WsCodec[Send]) {
  import WebSocketHub.*

  private def frame(value: Send): WebSocketChannelEvent =
    Read(WebSocketFrame.text(sendCodec.encode(value)))

  def send(value: Send): IO[WsError, Unit] =
    closed.isDone.flatMap {
      case true  => ZIO.fail(WsError.Closed)
      case false => channel.send(frame(value)).mapError(WsError.SendFailure(_))
    }

  def sendAll(values: Iterable[Send]): IO[WsError, Unit] =
    ZIO.foreachDiscard(values)(send)

  def receive1: IO[WsError, Receive] =
    inbound.take.flatMap {
      case Inbound.Message(value) => ZIO.succeed(value)
      case Inbound.Failure(error) => ZIO.fail(error)
      case Inbound.Closed(info)   => inbound.offer(Inbound.Closed(info)) *> ZIO.fail(WsError.Closed)
    }

  def receiveN(n: Int): IO[WsError, Chunk[Receive]] =
    ZIO.replicateZIO(n)(receive1).map(Chunk.fromIterable)

  /** Ends gracefully (not as a failure) once the connection closes. */
  def receiveStream: Stream[WsError, Receive] =
    ZStream.repeatZIOOption {
      inbound.take.flatMap {
        case Inbound.Message(value) => ZIO.succeed(value)
        case Inbound.Failure(error) => ZIO.fail(Some(error))
        case Inbound.Closed(info)   => inbound.offer(Inbound.Closed(info)) *> ZIO.fail(None)
      }
    }

  /** The SUPER important one — the lean form: a normal closure (1000) with no reason. */
  def close: IO[WsError, Unit] =
    close(WebSocketCloseStatus.Protocol1xxx.NormalClosure, None)

  /**
    * Close with an explicit [[WebSocketCloseStatus]] + optional reason. Idempotent; bounded by
    * `config.closeTimeout`. Fails with [[WsError.UnsendableCloseStatus]] for the receive-only protocol codes
    * (1005 / 1006 / 1015) that no endpoint may put on the wire.
    */
  def close(status: WebSocketCloseStatus, reason: Option[String]): IO[WsError, Unit] =
    closed.isDone.flatMap {
      case true =>
        ZIO.logInfo("hub.close : already closed")
      case false if !status.sendable =>
        ZIO.fail(WsError.UnsendableCloseStatus(status))
      case false =>
        closeRequested.set(true) *>
          ZIO.logInfo(s"hub.close.start : send Close(${status.code} = $status, $reason), then channel.shutdown") *>
          channel.send(Read(WebSocketFrame.Close(status.code, reason))).mapError(WsError.SendFailure(_)) *>
          channel.shutdown *>
          closed.await.timeoutFail(WsError.CloseTimeout(config.closeTimeout))(config.closeTimeout) *>
          ZIO.logInfo("hub.close.done (Unregistered observed)")
    }

  def isClosed: UIO[Boolean] = closed.isDone

  def awaitClosed: UIO[CloseInfo] = closed.await

}
object WebSocketHub {

  final case class Config(
      handshakeTimeout: Duration,
      closeTimeout: Duration,
  )
  object Config {
    val default: Config = Config(handshakeTimeout = 5.seconds, closeTimeout = 5.seconds)
  }

  /**
    * How the connection ended. `status` is the peer's Close-frame code when we saw one; `None` when WE
    * initiated the close (the peer's reply isn't observed) or the peer sent an out-of-range code; and the
    * receive-only `AbnormalClosure` (1006) is synthesized — as the RFC intends — when the peer went away
    * without any Close frame and we had not asked to close. An empty reason is `None`.
    */
  final case class CloseInfo(
      status: Option[WebSocketCloseStatus],
      reason: Option[String],
  )
  object CloseInfo {
    val none: CloseInfo = CloseInfo(status = None, reason = None)
  }

  sealed trait Inbound[+A]
  object Inbound {
    final case class Message[A](value: A) extends Inbound[A]
    final case class Failure(error: WsError) extends Inbound[Nothing]
    final case class Closed(info: CloseInfo) extends Inbound[Nothing]
  }

  /** Fragmented-message state: a non-final `Text`/`Binary` opens one; `Continuation`s extend it until `isFinal`. */
  private enum Fragments {
    case Idle
    case Text(buffer: Chunk[Byte])
    case Binary // already reported as unsupported; continuations are swallowed until the final one
  }

  private def utf8Bytes(text: String): Chunk[Byte] = Chunk.fromArray(text.getBytes(StandardCharsets.UTF_8))
  private def utf8String(bytes: Chunk[Byte]): String = new String(bytes.toArray, StandardCharsets.UTF_8)

  private def decodeInbound[Receive](text: String)(using codec: WsCodec[Receive]): Inbound[Receive] =
    codec.decode(text) match
      case Right(value) => Inbound.Message(value)
      case Left(error)  => Inbound.Failure(WsError.DecodingFailure(text, error))

  private def closeInfoFrom(code: Int, reason: Option[String]): CloseInfo =
    CloseInfo(status = WebSocketCloseStatus.fromCode(code), reason = reason.filter(_.nonEmpty))

  /** No Close frame from the peer and we didn't ask to close → the peer vanished: report 1006. */
  private def finalCloseInfo(frame: CloseInfo, closeWasRequested: Boolean): CloseInfo =
    if frame.status.isEmpty && !closeWasRequested then frame.copy(status = Some(WebSocketCloseStatus.Protocol1xxx.AbnormalClosure))
    else frame

  /** Every `WebSocketFrame` case, explicitly. */
  private def handleFrame[Receive](
      frame: WebSocketFrame,
      inbound: Queue[Inbound[Receive]],
      closeFrame: Ref[CloseInfo],
      fragments: Ref[Fragments],
  )(using WsCodec[Receive]): UIO[Unit] =
    // type patterns, not extractors: Text/Binary/Continuation have custom `unapply`s returning Option, which the
    // exhaustivity checker treats as refutable — only a type test lets the compiler prove every case is covered
    frame match
      case text: WebSocketFrame.Text if text.isFinal =>
        inbound.offer(decodeInbound[Receive](text.text)).unit
      case text: WebSocketFrame.Text =>
        ZIO.logDebug("hub.handler.fragment.start (text)") *> fragments.set(Fragments.Text(utf8Bytes(text.text)))
      case continuation: WebSocketFrame.Continuation =>
        fragments.get.flatMap {
          case Fragments.Text(acc) if continuation.isFinal => fragments.set(Fragments.Idle) *> inbound.offer(decodeInbound[Receive](utf8String(acc ++ continuation.buffer))).unit
          case Fragments.Text(acc)                         => fragments.set(Fragments.Text(acc ++ continuation.buffer))
          case Fragments.Binary if continuation.isFinal    => fragments.set(Fragments.Idle)
          case Fragments.Binary                            => ZIO.unit
          case Fragments.Idle                              => inbound.offer(Inbound.Failure(WsError.UnexpectedContinuation)).unit
        }
      case binary: WebSocketFrame.Binary =>
        fragments.set(if binary.isFinal then Fragments.Idle else Fragments.Binary) *>
          inbound.offer(Inbound.Failure(WsError.UnsupportedBinaryFrame(binary.bytes.length, binary.isFinal))).unit
      case WebSocketFrame.Ping =>
        ZIO.logDebug("hub.handler.ping (Netty replies with Pong itself)")
      case WebSocketFrame.Pong =>
        ZIO.logDebug("hub.handler.pong")
      case WebSocketFrame.Close(code, reason) =>
        ZIO.logInfo(s"hub.handler.closeFrame : code=$code reason=$reason") *> closeFrame.set(closeInfoFrom(code, reason))

  private def makeApp[Receive](
      channelPromise: Promise[Nothing, WebSocketChannel],
      ready: Promise[Nothing, Unit],
      inbound: Queue[Inbound[Receive]],
      closed: Promise[Nothing, CloseInfo],
      closeRequested: Ref[Boolean],
  )(using WsCodec[Receive]): WebSocketApp[Any] =
    Handler.webSocket { channel =>
      (Ref.make(CloseInfo.none) <*> Ref.make[Fragments](Fragments.Idle)).flatMap { (closeFrame, fragments) =>
        val loop: Task[Unit] =
          for {
            _ <- ZIO.logInfo("hub.handler.start")
            _ <- channelPromise.succeed(channel) // ESCAPE: hand the channel out to the hub
            // every ChannelEvent case, explicitly — `receiveAll` returns by itself on Unregistered / ExceptionCaught
            _ <- channel.receiveAll {
              case Registered                                      => ZIO.logDebug("hub.handler.registered")
              case UserEventTriggered(UserEvent.HandshakeComplete) => ZIO.logInfo("hub.handler.handshakeComplete") *> ready.succeed(())
              case UserEventTriggered(UserEvent.HandshakeTimeout)  => ZIO.logError("hub.handler.handshakeTimeout (connect will fail via HandshakeTimeout)")
              case Read(frame)                                     => handleFrame[Receive](frame, inbound, closeFrame, fragments)
              case ExceptionCaught(cause) => ZIO.logError(s"hub.handler.exceptionCaught : ${cause.getMessage}") *> inbound.offer(Inbound.Failure(WsError.ExceptionCaught(cause)))
              case Unregistered           => ZIO.logInfo("hub.handler.unregistered")
            }
          } yield ()

        // `ensuring` so the hub is told the connection is over on EVERY exit path (normal, failure, or
        // interruption when the enclosing scope closes) — otherwise `close`/`receive*` could wait forever.
        loop.ensuring {
          closeFrame.get.zip(closeRequested.get).flatMap { (frame, requested) =>
            val info: CloseInfo = finalCloseInfo(frame, requested)
            closed.succeed(info) *> inbound.offer(Inbound.Closed(info)) *> ZIO.logInfo(s"hub.handler.end : $info")
          }
        }
      }
    }.withConfig(WebSocketConfig.default.forwardCloseFrames(true).forwardPongFrames(true))

  def connect[Send, Receive](
      url: String,
      config: Config,
  )(using WsCodec[Send], WsCodec[Receive]): ZIO[Client & Scope, WsError, WebSocketHub[Send, Receive]] =
    for {
      channelPromise <- Promise.make[Nothing, WebSocketChannel]
      ready <- Promise.make[Nothing, Unit]
      inbound <- Queue.unbounded[Inbound[Receive]]
      closed <- Promise.make[Nothing, CloseInfo]
      closeRequested <- Ref.make(false)
      _ <- ZIO.logInfo(s"hub.connect : $url")
      resp <- makeApp(channelPromise, ready, inbound, closed, closeRequested).connect(url).mapError(WsError.ConnectFailure(_))
      _ <- ZIO.logInfo(s"hub.connect.response : ${resp.status}")
      channel <- channelPromise.await.timeoutFail(WsError.HandshakeTimeout(config.handshakeTimeout))(config.handshakeTimeout)
      _ <- ready.await.timeoutFail(WsError.HandshakeTimeout(config.handshakeTimeout))(config.handshakeTimeout)
      hub = new WebSocketHub[Send, Receive](channel, inbound, closed, closeRequested, config)
      // Safety net: closing the scope closes the connection even if the caller never called `close`.
      // Registered AFTER `connect`'s own finalizer, so it runs BEFORE zio-http tears the channel down.
      _ <- ZIO.addFinalizer {
        ZIO.logInfo("hub.finalizer.start") *>
          hub.close.catchAll { e => ZIO.logError(s"hub.finalizer.close failed : ${e.getMessage}") } *>
          ZIO.logInfo("hub.finalizer.end")
      }
      _ <- ZIO.logInfo("hub.connect.ready")
    } yield hub

}
