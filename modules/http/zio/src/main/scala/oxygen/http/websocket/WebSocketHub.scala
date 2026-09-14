package oxygen.http.websocket

import oxygen.http.client.{Client as OxygenClient, SendRequest}
import oxygen.http.websocket.WebSocketEvent.RichData
import zio.*
import zio.http.*
import zio.http.ChannelEvent.Read
import zio.stream.*

/**
  * A typed websocket hub: `send`/`receive` callable as ordinary methods OUTSIDE the zio-http handler (the
  * "escape the handler" shape), on EITHER side of the connection, with a `close` that must not deadlock.
  *
  * The same hub serves both ends: a server attaches one to the channel its `Handler.webSocket` receives
  * ([[WebSocketHub.attach]]); a client gets one back from [[WebSocketHub.connect]], which attaches inside the
  * connecting app's handler and hands the hub out through a promise.
  *
  * How the escape works — deliberately different from the old `RawWebSocket_Legacy` attempt:
  *   - the hub keeps the channel alive by draining [[WebSocketEvent.richEvents]] (the stream form of
  *     `receiveAll`) in its own fiber. That stream ends by itself on `Unregistered`, so nothing is ever parked
  *     on a "done" promise and nothing needs interrupting in order;
  *   - `send*` write straight to the channel (safe from any fiber);
  *   - the loop feeds every inbound message — undecoded, so a fragmented message never blocks the puller — into
  *     a queue that `receive*` drain and decode, and appends a `Closed` sentinel when the channel goes away. The
  *     sentinel is re-offered by whoever consumes it, so NO `receive` can ever block forever after the
  *     connection closes (a deadlock vector);
  *   - `close` = send our own Close frame (so the code is ours, not Netty's default `1000/"Bye"`) +
  *     `channel.shutdown` + await the `Unregistered`-fed promise under a timeout. Idempotent. A scope
  *     finalizer calls it if the user didn't.
  *
  * Frame-level concerns — fragment reassembly, close-code decoding, the event taxonomy — live in
  * [[WebSocketEvent]]; message encoding in [[WebSocketCodec]]; the hub matches every event case explicitly.
  */
final class WebSocketHub[Send, Receive] private (
    channel: WebSocketChannel,
    inbound: Queue[WebSocketHub.Inbound],
    closed: Promise[Nothing, WebSocketHub.CloseInfo],
    closeRequested: Ref[Boolean],
    config: WebSocketHub.Config,
)(using sendCodec: WebSocketCodec[Send], receiveCodec: WebSocketCodec[Receive]) {
  import WebSocketHub.*

  def send(value: Send): IO[WebSocketError, Unit] =
    closed.isDone.flatMap {
      case true  => ZIO.fail(WebSocketError.Closed)
      case false => sendData(channel, sendCodec.encode(value)).mapError(WebSocketError.SendFailure(_))
    }

  def sendAll(values: Iterable[Send]): IO[WebSocketError, Unit] =
    ZIO.foreachDiscard(values)(send)

  def receive1: IO[WebSocketError, Receive] =
    inbound.take.flatMap {
      case Inbound.Message(data)  => receiveCodec.decode(data).mapError(WebSocketError.DecodingFailure(_))
      case Inbound.Failure(error) => ZIO.fail(error)
      case Inbound.Closed(info)   => inbound.offer(Inbound.Closed(info)) *> ZIO.fail(WebSocketError.Closed)
    }

  def receiveN(n: Int): IO[WebSocketError, Chunk[Receive]] =
    ZIO.replicateZIO(n)(receive1).map(Chunk.fromIterable)

  /** Ends gracefully (not as a failure) once the connection closes. */
  def receiveStream: Stream[WebSocketError, Receive] =
    ZStream.repeatZIOOption {
      inbound.take.flatMap {
        case Inbound.Message(data)  => receiveCodec.decode(data).mapError { e => Some(WebSocketError.DecodingFailure(e)) }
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

  /** What zio-http must forward for the hub to see the whole lifecycle. */
  val webSocketConfig: WebSocketConfig =
    WebSocketConfig.default.forwardCloseFrames(true).forwardPongFrames(true)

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

  sealed trait Inbound
  object Inbound {
    final case class Message(data: RichData) extends Inbound
    final case class Failure(error: WebSocketError) extends Inbound
    final case class Closed(info: CloseInfo) extends Inbound
  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Sending
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  private def frame(f: WebSocketFrame): WebSocketChannelEvent = Read(f)

  /**
    * A `Const` is one final frame. A `Stream` is sent fragmented: an EMPTY non-final opening frame (which fixes
    * the message kind — text or binary — and is RFC-valid), one continuation per part, then an empty final
    * continuation. Opening with an empty frame means no part has to be held back to learn which one is last, and
    * text parts can be sent as raw bytes (a `Text` frame takes a `String`, which a byte-split part might not be).
    */
  private def sendData(channel: WebSocketChannel, data: RichData): Task[Unit] =
    data match
      case RichData.ConstText(text)      => channel.send(frame(WebSocketFrame.Text(text, true)))
      case RichData.ConstBinary(bytes)   => channel.send(frame(WebSocketFrame.Binary(bytes, true)))
      case stream: RichData.TextStream   => channel.send(frame(WebSocketFrame.Text("", false))) *> sendFragments(channel, stream.bytes)
      case stream: RichData.BinaryStream => channel.send(frame(WebSocketFrame.Binary(Chunk.empty, false))) *> sendFragments(channel, stream.bytes)

  private def sendFragments(channel: WebSocketChannel, parts: UStream[Chunk[Byte]]): Task[Unit] =
    parts.runForeach { part => channel.send(frame(WebSocketFrame.Continuation(part, false))) } *>
      channel.send(frame(WebSocketFrame.Continuation(Chunk.empty, true)))

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Attaching
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /** No Close frame from the peer and we didn't ask to close → the peer vanished: report 1006. */
  private def finalCloseInfo(frame: CloseInfo, closeWasRequested: Boolean): CloseInfo =
    if frame.status.isEmpty && !closeWasRequested then frame.copy(status = Some(WebSocketCloseStatus.Protocol1xxx.AbnormalClosure))
    else frame

  /** Every [[WebSocketEvent]] case, explicitly — whole messages only; the frame-level work is done upstream. */
  private def onEvent(
      event: WebSocketEvent[RichData],
      ready: Promise[Nothing, Unit],
      inbound: Queue[Inbound],
      closeFrame: Ref[CloseInfo],
  ): UIO[Unit] =
    event match
      case WebSocketEvent.Registered                             => ZIO.logDebug("hub.handler.registered")
      case WebSocketEvent.HandshakeComplete                      => ZIO.logInfo("hub.handler.handshakeComplete") *> ready.succeed(()).unit
      case WebSocketEvent.HandshakeTimeout                       => ZIO.logError("hub.handler.handshakeTimeout")
      case WebSocketEvent.Ping                                   => ZIO.logDebug("hub.handler.ping (Netty replies with Pong itself)")
      case WebSocketEvent.Pong                                   => ZIO.logDebug("hub.handler.pong")
      case WebSocketEvent.Close(status, reason)                  => ZIO.logInfo(s"hub.handler.closeFrame : status=$status reason=$reason") *> closeFrame.set(CloseInfo(Some(status), reason))
      case WebSocketEvent.ExceptionCaught(error: WebSocketError) => ZIO.logError(s"hub.handler.protocolViolation : ${error.getMessage}") *> inbound.offer(Inbound.Failure(error)).unit
      case WebSocketEvent.ExceptionCaught(cause) => ZIO.logError(s"hub.handler.exceptionCaught : ${cause.getMessage}") *> inbound.offer(Inbound.Failure(WebSocketError.ExceptionCaught(cause))).unit
      case WebSocketEvent.Unregistered           => ZIO.logInfo("hub.handler.unregistered")
      case WebSocketEvent.Data(data)             => inbound.offer(Inbound.Message(data)).unit

  /**
    * Attach a hub to a live channel (either side). The event loop runs in a fiber bound to the given `Scope`,
    * and the hub is handed back once the handshake completes — so a `send` can never race the upgrade. Fails
    * with [[WebSocketError.HandshakeFailed]] if the channel ends first, or [[WebSocketError.HandshakeTimeout]].
    */
  def attach[Send, Receive](
      channel: WebSocketChannel,
      config: Config,
  )(using WebSocketCodec[Send], WebSocketCodec[Receive]): ZIO[Scope, WebSocketError, WebSocketHub[Send, Receive]] =
    for {
      ready <- Promise.make[Nothing, Unit]
      inbound <- Queue.unbounded[Inbound]
      closed <- Promise.make[Nothing, CloseInfo]
      closeRequested <- Ref.make(false)
      closeFrame <- Ref.make(CloseInfo.none)
      loop: Task[Unit] =
        ZIO.logInfo("hub.handler.start") *>
          WebSocketEvent.richEvents(channel).runForeach { event => onEvent(event, ready, inbound, closeFrame) }
      // `ensuring` so the hub is told the connection is over on EVERY exit path (normal, failure, or
      // interruption when the enclosing scope closes) — otherwise `close`/`receive*` could wait forever.
      _ <- loop.ensuring {
        closeFrame.get.zip(closeRequested.get).flatMap { (frame, requested) =>
          val info: CloseInfo = finalCloseInfo(frame, requested)
          closed.succeed(info) *> inbound.offer(Inbound.Closed(info)) *> ZIO.logInfo(s"hub.handler.end : $info")
        }
      }.forkScoped
      _ <- ready.await
        .raceFirst(closed.await.flatMap { info => ZIO.fail(WebSocketError.HandshakeFailed(info)) })
        .timeoutFail(WebSocketError.HandshakeTimeout(config.handshakeTimeout))(config.handshakeTimeout)
    } yield new WebSocketHub[Send, Receive](channel, inbound, closed, closeRequested, config)

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Connecting (client side)
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /**
    * The connecting app: attaches a hub inside the handler, hands it out through `hubPromise`, and keeps the
    * handler (and so the hub's scope) alive until the connection is over.
    */
  private def makeApp[Send, Receive](
      hubPromise: Promise[WebSocketError, WebSocketHub[Send, Receive]],
      config: Config,
  )(using WebSocketCodec[Send], WebSocketCodec[Receive]): WebSocketApp[Any] =
    Handler.webSocket { channel =>
      ZIO.scoped {
        attach[Send, Receive](channel, config).foldZIO(
          error => hubPromise.fail(error),
          hub => hubPromise.succeed(hub) *> hub.awaitClosed, // ESCAPE: hand the hub out, then stay alive until the channel is gone
        )
      }
    }.withConfig(webSocketConfig)

  private def awaitHub[Send, Receive](
      hubPromise: Promise[WebSocketError, WebSocketHub[Send, Receive]],
      config: Config,
  ): ZIO[Scope, WebSocketError, WebSocketHub[Send, Receive]] =
    for {
      hub <- hubPromise.await.timeoutFail(WebSocketError.HandshakeTimeout(config.handshakeTimeout))(config.handshakeTimeout)
      // Safety net: closing the scope closes the connection even if the caller never called `close`.
      // Registered AFTER the connect's own finalizer, so it runs BEFORE zio-http tears the channel down.
      _ <- ZIO.addFinalizer {
        ZIO.logInfo("hub.finalizer.start") *>
          hub.close.catchAll { e => ZIO.logError(s"hub.finalizer.close failed : ${e.getMessage}") } *>
          ZIO.logInfo("hub.finalizer.end")
      }
      _ <- ZIO.logInfo("hub.connect.ready")
    } yield hub

  /** Connect by URL, using a raw zio-http [[Client]] from the environment. */
  def connect[Send, Receive](
      url: String,
      config: Config,
  )(using WebSocketCodec[Send], WebSocketCodec[Receive]): ZIO[Client & Scope, WebSocketError, WebSocketHub[Send, Receive]] =
    for {
      hubPromise <- Promise.make[WebSocketError, WebSocketHub[Send, Receive]]
      _ <- ZIO.logInfo(s"hub.connect : $url")
      resp <- makeApp(hubPromise, config).connect(url).mapError(WebSocketError.ConnectFailure(_))
      _ <- ZIO.logInfo(s"hub.connect.response : ${resp.status}")
      hub <- awaitHub(hubPromise, config)
    } yield hub

  /** Connect through an oxygen-http [[OxygenClient]] with an already-encoded request (what a derived client does). */
  def connect[Send, Receive](
      client: OxygenClient,
      request: SendRequest,
      extras: OxygenClient.RequestExtras,
      config: Config,
  )(using WebSocketCodec[Send], WebSocketCodec[Receive]): ZIO[Scope, WebSocketError, WebSocketHub[Send, Receive]] =
    for {
      hubPromise <- Promise.make[WebSocketError, WebSocketHub[Send, Receive]]
      _ <- ZIO.logInfo(s"hub.connect : ${extras.apiName}.${extras.endpointName}")
      resp <- client.connect(request, makeApp(hubPromise, config), extras).mapError(WebSocketError.ConnectFailure(_))
      _ <- ZIO.logInfo(s"hub.connect.response : ${resp.status}")
      hub <- awaitHub(hubPromise, config)
    } yield hub

}
