package websocketTesting

import oxygen.cli.*
import oxygen.executable.*
import zio.*
import zio.http.*
import zio.http.ChannelEvent.{ExceptionCaught, Read, Unregistered, UserEvent, UserEventTriggered}

/**
  * `client` sub-app (`@execute`): connects to the server, sends `--count` messages, then terminates the
  * connection from whichever side `--close-by` names (`client` | `server`), and exits cleanly.
  *
  * STEP 1 — the "contained" pattern: everything happens INSIDE `Handler.webSocket { channel => … }`.
  * The hub that lets send/receive escape the handler comes next, on top of this.
  *
  * Every wait has a timeout. A hang here is the finalizer-deadlock hazard this ticket exists to solve, and
  * a timeout turns it into a logged finding instead of a wedged JVM. The client is wrapped in its OWN
  * `ZIO.scoped` (not the CliApp's outer scope) so Client/channel teardown provably runs before exit.
  */
final case class ClientApp() extends CliApp[Any, Any] derives CompiledCliApp.DeriveSubApp {

  /** The scripted conversation, run as a child fiber of the handler once the handshake is complete. */
  private def script(channel: WebSocketChannel, ready: Promise[Nothing, Unit], count: Int, closeBy: String): Task[Unit] =
    for {
      _ <- ready.await.timeoutFail(new RuntimeException("timed out waiting for handshake"))(5.seconds)
      _ <- ZIO.foreachDiscard(1 to count) { i =>
        ZIO.logInfo(s"client.send : msg-$i") *>
          channel.send(Read(WebSocketFrame.text(s"msg-$i"))) *>
          Clock.sleep(100.millis)
      }
      _ <- closeBy match {
        case "server" =>
          ZIO.logInfo("client.send : end (asking SERVER to terminate)") *>
            channel.send(Read(WebSocketFrame.text("end")))
        case _ =>
          ZIO.logInfo("client.channel.shutdown (CLIENT terminates)") *>
            channel.shutdown
      }
    } yield ()

  private def app(done: Promise[Nothing, Unit], count: Int, closeBy: String): WebSocketApp[Any] =
    Handler.webSocket { channel =>
      for {
        _ <- ZIO.logInfo("client.channel.start")
        ready <- Promise.make[Nothing, Unit]
        scriptFiber <- script(channel, ready, count, closeBy).fork
        // `receiveAll` is the main loop: it returns once the channel is Unregistered (or an exception is caught)
        _ <- channel.receiveAll {
          case UserEventTriggered(UserEvent.HandshakeComplete) =>
            ZIO.logInfo("client.handshakeComplete") *> ready.succeed(())
          case Read(WebSocketFrame.Text(text)) =>
            ZIO.logInfo(s"client.received.text : $text")
          case Read(WebSocketFrame.Close(status, reason)) =>
            ZIO.logInfo(s"client.received.close : status=$status reason=$reason")
          case ExceptionCaught(cause) =>
            ZIO.logError(s"client.exceptionCaught : ${cause.getMessage}")
          case Unregistered =>
            ZIO.logInfo("client.unregistered (channel closed)")
          case other =>
            ZIO.logInfo(s"client.received.other : $other")
        }
        _ <- ZIO.logInfo("client.channel.receiveAll.ended")
        scriptExit <- scriptFiber.await.timeout(2.seconds)
        _ <- scriptExit match {
          case Some(Exit.Success(_))     => ZIO.logInfo("client.script.done")
          case Some(Exit.Failure(cause)) => ZIO.logErrorCause("client.script.failed", cause)
          case None                      => ZIO.logError("client.script.TIMEOUT (still running after channel closed)")
        }
        _ <- ZIO.logInfo("client.channel.end")
        _ <- done.succeed(())
      } yield ()
    }.withConfig(WebSocketConfig.default.forwardCloseFrames(true).forwardPongFrames(true))

  @execute
  def run(
      @named url: String = "ws://localhost:7000/ws",
      @named count: Int = 3,
      @named closeBy: String = "client",
      @named timeoutSeconds: Int = 15,
  ): Effect =
    for {
      _ <- ZIO.logInfo(s"client.start url=$url count=$count closeBy=$closeBy")
      _ <- ZIO
        .scoped {
          for {
            done <- Promise.make[Nothing, Unit]
            _ <- ZIO.addFinalizer(ZIO.logInfo("client.scope.finalizer (channel teardown)"))
            resp <- app(done, count, closeBy).connect(url)
            _ <- ZIO.logInfo(s"client.connected : ${resp.status}")
            finished <- done.await.timeout(timeoutSeconds.seconds)
            _ <- finished match {
              case Some(_) => ZIO.logInfo("client.handler.done")
              case None    => ZIO.logError(s"client.handler.TIMEOUT after ${timeoutSeconds}s — POSSIBLE DEADLOCK")
            }
            _ <- ZIO.logInfo("client.scope.closing")
          } yield ()
        }
        .provide(Client.default)
      _ <- ZIO.logInfo("client.scope.closed (Client torn down)")
      _ <- ZIO.logInfo("client.exit")
    } yield ()

}
