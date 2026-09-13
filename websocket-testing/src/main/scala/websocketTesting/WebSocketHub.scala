package websocketTesting

import zio.*
import zio.http.*
import zio.http.ChannelEvent.{ExceptionCaught, Read, Unregistered, UserEvent, UserEventTriggered}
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
  *   - `close` = `channel.shutdown` (a graceful Close-frame handshake) + await the `Unregistered`-fed promise
  *     under a timeout. Idempotent. A scope finalizer calls it if the user didn't.
  */
final class WebSocketHub[Send, Receive] private (
    channel: WebSocketChannel,
    inbound: Queue[WebSocketHub.Inbound[Receive]],
    closed: Promise[Nothing, WebSocketHub.CloseInfo],
    closeTimeout: Duration,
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

  /**
    * The SUPER important one. Idempotent; bounded by `closeTimeout`.
    *
    * `status` is the RFC 6455 close code (NOT an HTTP status): 1000 = normal closure, 1001 = going away,
    * 3000–3999 = IANA-registered, 4000–4999 = app-private. `channel.shutdown` alone always sends Netty's
    * default `1000 / "Bye"`, so to control the code we send the Close frame ourselves first.
    */
  def close(status: Int = 1000, reason: Option[String] = None): IO[WsError, Unit] =
    closed.isDone.flatMap {
      case true =>
        ZIO.logInfo("hub.close : already closed")
      case false =>
        ZIO.logInfo(s"hub.close.start : send Close($status, $reason), then channel.shutdown") *>
          channel.send(Read(WebSocketFrame.Close(status, reason))).mapError(WsError.SendFailure(_)) *>
          channel.shutdown *>
          closed.await.timeoutFail(WsError.CloseTimeout(closeTimeout))(closeTimeout) *>
          ZIO.logInfo("hub.close.done (Unregistered observed)")
    }

  def isClosed: UIO[Boolean] = closed.isDone

  def awaitClosed: UIO[CloseInfo] = closed.await

}
object WebSocketHub {

  /** What we learned from the peer's Close frame, if we saw one before `Unregistered`. */
  final case class CloseInfo(status: Option[Int], reason: Option[String])

  sealed trait Inbound[+A]
  object Inbound {
    final case class Message[A](value: A) extends Inbound[A]
    final case class Failure(error: WsError) extends Inbound[Nothing]
    final case class Closed(info: CloseInfo) extends Inbound[Nothing]
  }

  private def makeApp[Receive](
      channelPromise: Promise[Nothing, WebSocketChannel],
      ready: Promise[Nothing, Unit],
      inbound: Queue[Inbound[Receive]],
      closed: Promise[Nothing, CloseInfo],
  )(using receiveCodec: WsCodec[Receive]): WebSocketApp[Any] =
    Handler.webSocket { channel =>
      Ref.make(CloseInfo(None, None)).flatMap { closeFrame =>
        val loop: Task[Unit] =
          for {
            _ <- ZIO.logInfo("hub.handler.start")
            _ <- channelPromise.succeed(channel) // ESCAPE: hand the channel out to the hub
            _ <- channel.receiveAll {
              case UserEventTriggered(UserEvent.HandshakeComplete) =>
                ZIO.logInfo("hub.handler.handshakeComplete") *> ready.succeed(())
              case Read(WebSocketFrame.Text(text)) =>
                receiveCodec.decode(text) match {
                  case Right(value) => inbound.offer(Inbound.Message(value))
                  case Left(error)  => inbound.offer(Inbound.Failure(WsError.DecodingFailure(text, error)))
                }
              case Read(WebSocketFrame.Close(status, reason)) =>
                ZIO.logInfo(s"hub.handler.closeFrame : status=$status reason=$reason") *>
                  closeFrame.set(CloseInfo(Some(status), reason))
              case ExceptionCaught(cause) =>
                ZIO.logError(s"hub.handler.exceptionCaught : ${cause.getMessage}") *>
                  inbound.offer(Inbound.Failure(WsError.ExceptionCaught(cause)))
              case Unregistered =>
                ZIO.logInfo("hub.handler.unregistered")
              case other =>
                ZIO.logDebug(s"hub.handler.other : $other")
            }
          } yield ()

        // `ensuring` so the hub is told the connection is over on EVERY exit path (normal, failure, or
        // interruption when the enclosing scope closes) — otherwise `close`/`receive*` could wait forever.
        loop.ensuring {
          closeFrame.get.flatMap { info => closed.succeed(info) *> inbound.offer(Inbound.Closed(info)) } *>
            ZIO.logInfo("hub.handler.end")
        }
      }
    }.withConfig(WebSocketConfig.default.forwardCloseFrames(true).forwardPongFrames(true))

  def connect[Send, Receive](
      url: String,
      handshakeTimeout: Duration = 5.seconds,
      closeTimeout: Duration = 5.seconds,
  )(using WsCodec[Send], WsCodec[Receive]): ZIO[Client & Scope, WsError, WebSocketHub[Send, Receive]] =
    for {
      channelPromise <- Promise.make[Nothing, WebSocketChannel]
      ready <- Promise.make[Nothing, Unit]
      inbound <- Queue.unbounded[Inbound[Receive]]
      closed <- Promise.make[Nothing, CloseInfo]
      _ <- ZIO.logInfo(s"hub.connect : $url")
      resp <- makeApp(channelPromise, ready, inbound, closed).connect(url).mapError(WsError.ConnectFailure(_))
      _ <- ZIO.logInfo(s"hub.connect.response : ${resp.status}")
      channel <- channelPromise.await.timeoutFail(WsError.HandshakeTimeout(handshakeTimeout))(handshakeTimeout)
      _ <- ready.await.timeoutFail(WsError.HandshakeTimeout(handshakeTimeout))(handshakeTimeout)
      hub = new WebSocketHub[Send, Receive](channel, inbound, closed, closeTimeout)
      // Safety net: closing the scope closes the connection even if the caller never called `close`.
      // Registered AFTER `connect`'s own finalizer, so it runs BEFORE zio-http tears the channel down.
      _ <- ZIO.addFinalizer {
        ZIO.logInfo("hub.finalizer.start") *>
          hub.close().catchAll { e => ZIO.logError(s"hub.finalizer.close failed : ${e.getMessage}") } *>
          ZIO.logInfo("hub.finalizer.end")
      }
      _ <- ZIO.logInfo("hub.connect.ready")
    } yield hub

}
