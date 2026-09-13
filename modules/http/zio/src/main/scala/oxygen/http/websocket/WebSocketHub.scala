package oxygen.http.websocket

import oxygen.http.websocket.WebSocketEvent.RichData
import zio.*
import zio.http.*
import zio.http.ChannelEvent.Read
import zio.stream.*

/**
  * Client-side typed websocket hub: `send`/`receive` callable as ordinary methods OUTSIDE the zio-http handler
  * (the "escape the handler" shape), with a `close` that must not deadlock.
  *
  * How the escape works — deliberately different from the old `RawWebSocket_Legacy` attempt:
  *   - the handler hands the live [[WebSocketChannel]] out through a Promise, then keeps itself alive by
  *     draining [[WebSocketEvent.events]] (the stream form of `receiveAll`). That stream ends by itself on
  *     `Unregistered`, so nothing is ever parked on a "done" promise and nothing needs interrupting in order;
  *   - `send*` write straight to the channel (safe from any fiber);
  *   - the handler feeds every inbound message into a queue that `receive*` drain, and appends a `Closed`
  *     sentinel when the channel goes away. The sentinel is re-offered by whoever consumes it, so NO
  *     `receive` can ever block forever after the connection closes (a deadlock vector);
  *   - `close` = send our own Close frame (so the code is ours, not Netty's default `1000/"Bye"`) +
  *     `channel.shutdown` + await the `Unregistered`-fed promise under a timeout. Idempotent. A scope
  *     finalizer calls it if the user didn't.
  *
  * Frame-level concerns — fragment reassembly, close-code decoding, the event taxonomy — live in
  * [[WebSocketEvent]]; the hub consumes whole messages and matches every event case explicitly.
  */
final class WebSocketHub[Send, Receive] private (
    channel: WebSocketChannel,
    inbound: Queue[WebSocketHub.Inbound[Receive]],
    closed: Promise[Nothing, WebSocketHub.CloseInfo],
    closeRequested: Ref[Boolean],
    config: WebSocketHub.Config,
)(using sendCodec: WebSocketCodec[Send]) {
  import WebSocketHub.*

  private def frame(value: Send): WebSocketChannelEvent =
    Read(WebSocketFrame.text(sendCodec.encode(value)))

  def send(value: Send): IO[WebSocketError, Unit] =
    closed.isDone.flatMap {
      case true  => ZIO.fail(WebSocketError.Closed)
      case false => channel.send(frame(value)).mapError(WebSocketError.SendFailure(_))
    }

  def sendAll(values: Iterable[Send]): IO[WebSocketError, Unit] =
    ZIO.foreachDiscard(values)(send)

  def receive1: IO[WebSocketError, Receive] =
    inbound.take.flatMap {
      case Inbound.Message(value) => ZIO.succeed(value)
      case Inbound.Failure(error) => ZIO.fail(error)
      case Inbound.Closed(info)   => inbound.offer(Inbound.Closed(info)) *> ZIO.fail(WebSocketError.Closed)
    }

  def receiveN(n: Int): IO[WebSocketError, Chunk[Receive]] =
    ZIO.replicateZIO(n)(receive1).map(Chunk.fromIterable)

  /** Ends gracefully (not as a failure) once the connection closes. */
  def receiveStream: Stream[WebSocketError, Receive] =
    ZStream.repeatZIOOption {
      inbound.take.flatMap {
        case Inbound.Message(value) => ZIO.succeed(value)
        case Inbound.Failure(error) => ZIO.fail(Some(error))
        case Inbound.Closed(info)   => inbound.offer(Inbound.Closed(info)) *> ZIO.fail(None)
      }
    }

  /** The SUPER important one — the lean form: a normal closure (1000) with no reason. */
  def close: IO[WebSocketError, Unit] =
    close(WebSocketCloseStatus.Protocol1xxx.NormalClosure, None)

  /**
    * Close with an explicit [[WebSocketCloseStatus]] + optional reason. Idempotent; bounded by
    * `config.closeTimeout`. Fails with [[WebSocketError.UnsendableCloseStatus]] for the receive-only protocol codes
    * (1005 / 1006 / 1015) that no endpoint may put on the wire.
    */
  def close(status: WebSocketCloseStatus, reason: Option[String]): IO[WebSocketError, Unit] =
    closed.isDone.flatMap {
      case true =>
        ZIO.logInfo("hub.close : already closed")
      case false if !status.sendable =>
        ZIO.fail(WebSocketError.UnsendableCloseStatus(status))
      case false =>
        closeRequested.set(true) *>
          ZIO.logInfo(s"hub.close.start : send Close(${status.code} = $status, $reason), then channel.shutdown") *>
          // best-effort: if the channel is already gone the frame can't be sent, but shutdown + awaiting `closed` still ends things correctly
          channel.send(Read(WebSocketFrame.Close(status.code, reason))).catchAll { e => ZIO.logWarning(s"hub.close : Close frame not sent (channel already gone?) : ${e.getMessage}") } *>
          channel.shutdown *>
          closed.await.timeoutFail(WebSocketError.CloseTimeout(config.closeTimeout))(config.closeTimeout) *>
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
    final case class Failure(error: WebSocketError) extends Inbound[Nothing]
    final case class Closed(info: CloseInfo) extends Inbound[Nothing]
  }

  private def decodeInbound[Receive](text: String)(using codec: WebSocketCodec[Receive]): Inbound[Receive] =
    codec.decode(text) match
      case Right(value) => Inbound.Message(value)
      case Left(error)  => Inbound.Failure(WebSocketError.DecodingFailure(text, error))

  /** No Close frame from the peer and we didn't ask to close → the peer vanished: report 1006. */
  private def finalCloseInfo(frame: CloseInfo, closeWasRequested: Boolean): CloseInfo =
    if frame.status.isEmpty && !closeWasRequested then frame.copy(status = Some(WebSocketCloseStatus.Protocol1xxx.AbnormalClosure))
    else frame

  /** Every [[WebSocketEvent]] case, explicitly — whole messages only; the frame-level work is done upstream. */
  private def onEvent[Receive](
      event: WebSocketEvent[RichData.Const],
      ready: Promise[Nothing, Unit],
      inbound: Queue[Inbound[Receive]],
      closeFrame: Ref[CloseInfo],
  )(using WebSocketCodec[Receive]): UIO[Unit] =
    event match
      case WebSocketEvent.Registered                             => ZIO.logDebug("hub.handler.registered")
      case WebSocketEvent.HandshakeComplete                      => ZIO.logInfo("hub.handler.handshakeComplete") *> ready.succeed(()).unit
      case WebSocketEvent.HandshakeTimeout                       => ZIO.logError("hub.handler.handshakeTimeout (connect will fail via HandshakeTimeout)")
      case WebSocketEvent.Ping                                   => ZIO.logDebug("hub.handler.ping (Netty replies with Pong itself)")
      case WebSocketEvent.Pong                                   => ZIO.logDebug("hub.handler.pong")
      case WebSocketEvent.Close(status, reason)                  => ZIO.logInfo(s"hub.handler.closeFrame : status=$status reason=$reason") *> closeFrame.set(CloseInfo(Some(status), reason))
      case WebSocketEvent.ExceptionCaught(error: WebSocketError) => ZIO.logError(s"hub.handler.protocolViolation : ${error.getMessage}") *> inbound.offer(Inbound.Failure(error)).unit
      case WebSocketEvent.ExceptionCaught(cause) => ZIO.logError(s"hub.handler.exceptionCaught : ${cause.getMessage}") *> inbound.offer(Inbound.Failure(WebSocketError.ExceptionCaught(cause))).unit
      case WebSocketEvent.Unregistered           => ZIO.logInfo("hub.handler.unregistered")
      case WebSocketEvent.Data(RichData.ConstText(text))    => inbound.offer(decodeInbound[Receive](text)).unit
      case WebSocketEvent.Data(RichData.ConstBinary(bytes)) => inbound.offer(Inbound.Failure(WebSocketError.UnsupportedBinaryMessage(bytes.length))).unit

  private def makeApp[Receive](
      channelPromise: Promise[Nothing, WebSocketChannel],
      ready: Promise[Nothing, Unit],
      inbound: Queue[Inbound[Receive]],
      closed: Promise[Nothing, CloseInfo],
      closeRequested: Ref[Boolean],
  )(using WebSocketCodec[Receive]): WebSocketApp[Any] =
    Handler.webSocket { channel =>
      Ref.make(CloseInfo.none).flatMap { closeFrame =>
        val loop: Task[Unit] =
          ZIO.logInfo("hub.handler.start") *>
            channelPromise.succeed(channel) *> // ESCAPE: hand the channel out to the hub
            WebSocketEvent.events(channel).runForeach { event => onEvent[Receive](event, ready, inbound, closeFrame) }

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
  )(using WebSocketCodec[Send], WebSocketCodec[Receive]): ZIO[Client & Scope, WebSocketError, WebSocketHub[Send, Receive]] =
    for {
      channelPromise <- Promise.make[Nothing, WebSocketChannel]
      ready <- Promise.make[Nothing, Unit]
      inbound <- Queue.unbounded[Inbound[Receive]]
      closed <- Promise.make[Nothing, CloseInfo]
      closeRequested <- Ref.make(false)
      _ <- ZIO.logInfo(s"hub.connect : $url")
      resp <- makeApp(channelPromise, ready, inbound, closed, closeRequested).connect(url).mapError(WebSocketError.ConnectFailure(_))
      _ <- ZIO.logInfo(s"hub.connect.response : ${resp.status}")
      channel <- channelPromise.await.timeoutFail(WebSocketError.HandshakeTimeout(config.handshakeTimeout))(config.handshakeTimeout)
      _ <- ready.await.timeoutFail(WebSocketError.HandshakeTimeout(config.handshakeTimeout))(config.handshakeTimeout)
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
