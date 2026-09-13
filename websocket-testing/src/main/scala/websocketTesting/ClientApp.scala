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
  * Two modes, kept side by side on purpose:
  *   - `--mode hub` (default): STEP 2 — the [[WebSocketHub]] "escape the handler" shape; exercises all six
  *     hub methods. `--skip-close` deliberately never calls `close`, to probe the scope-finalizer path.
  *   - `--mode contained`: STEP 1 — everything inside `Handler.webSocket { channel => … }`. Known-good
  *     baseline, kept as the regression reference.
  *
  * Every wait has a timeout. A hang here is the finalizer-deadlock hazard this ticket exists to solve, and
  * a timeout turns it into a logged finding instead of a wedged JVM. The client is wrapped in its OWN
  * `ZIO.scoped` (not the CliApp's outer scope) so Client/channel teardown provably runs before exit.
  */
final case class ClientApp() extends CliApp[Any, Any] derives CompiledCliApp.DeriveSubApp {

  // ── STEP 2: hub mode ─────────────────────────────────────────────────────────────────────────────────

  private def hubScript(
      hub: WebSocketHub[String, String],
      count: Int,
      closeBy: String,
      skipClose: Boolean,
      closeStatus: WebSocketCloseStatus,
      closeReason: Option[String],
  ): IO[WsError, Unit] =
    for {
      greeting <- hub.receive1
      _ <- ZIO.logInfo(s"hub.client.receive1 (greeting) : $greeting")
      msgs = (1 to count).map { i => s"msg-$i" }
      _ <- ZIO.logInfo(s"hub.client.sendAll : ${msgs.mkString(", ")}")
      _ <- hub.sendAll(msgs)
      echoes <- hub.receiveN(count)
      _ <- ZIO.logInfo(s"hub.client.receiveN($count) : ${echoes.mkString(", ")}")
      _ <- closeBy match {
        case "server" =>
          ZIO.logInfo("hub.client.send : end (asking SERVER to terminate)") *>
            hub.send("end") *>
            ZIO.logInfo("hub.client.receiveStream (should end by itself when the server closes)") *>
            hub.receiveStream.runForeach { m => ZIO.logInfo(s"hub.client.stream.received : $m") } *>
            ZIO.logInfo("hub.client.receiveStream.ended")
        case _ if skipClose =>
          ZIO.logInfo("hub.client : --skip-close → NOT calling close; relying on the scope finalizer")
        case _ =>
          ZIO.logInfo(s"hub.client.close(${closeStatus.code} = $closeStatus, $closeReason) (CLIENT terminates)") *>
            hub.close(closeStatus, closeReason)
      }
    } yield ()

  private def hubRun(
      url: String,
      count: Int,
      closeBy: String,
      skipClose: Boolean,
      closeStatus: Int,
      closeReason: Option[String],
      timeoutSeconds: Int,
  ): ZIO[Client & Scope, WsError, Unit] =
    for {
      status <- ZIO.fromOption(WebSocketCloseStatus.fromCode(closeStatus)).orElseFail(WsError.InvalidCloseCode(closeStatus))
      hub <- WebSocketHub.connect[String, String](url, WebSocketHub.Config.default)
      outcome <- hubScript(hub, count, closeBy, skipClose, status, closeReason).timeout(timeoutSeconds.seconds)
      _ <- outcome match {
        case Some(_) => ZIO.logInfo("hub.client.script.done")
        case None    => ZIO.logError(s"hub.client.script.TIMEOUT after ${timeoutSeconds}s — POSSIBLE DEADLOCK")
      }
      _ <- ZIO.logInfo("hub.client.scope.closing")
    } yield ()

  // ── STEP 1: contained mode (baseline) ────────────────────────────────────────────────────────────────

  /** The scripted conversation, run as a child fiber of the handler once the handshake is complete. */
  private def containedScript(channel: WebSocketChannel, ready: Promise[Nothing, Unit], count: Int, closeBy: String): Task[Unit] =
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

  private def containedApp(done: Promise[Nothing, Unit], count: Int, closeBy: String): WebSocketApp[Any] =
    Handler.webSocket { channel =>
      for {
        _ <- ZIO.logInfo("client.channel.start")
        ready <- Promise.make[Nothing, Unit]
        scriptFiber <- containedScript(channel, ready, count, closeBy).fork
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

  private def containedRun(url: String, count: Int, closeBy: String, timeoutSeconds: Int): ZIO[Client & Scope, Throwable, Unit] =
    for {
      done <- Promise.make[Nothing, Unit]
      _ <- ZIO.addFinalizer(ZIO.logInfo("client.scope.finalizer (channel teardown)"))
      resp <- containedApp(done, count, closeBy).connect(url)
      _ <- ZIO.logInfo(s"client.connected : ${resp.status}")
      finished <- done.await.timeout(timeoutSeconds.seconds)
      _ <- finished match {
        case Some(_) => ZIO.logInfo("client.handler.done")
        case None    => ZIO.logError(s"client.handler.TIMEOUT after ${timeoutSeconds}s — POSSIBLE DEADLOCK")
      }
      _ <- ZIO.logInfo("client.scope.closing")
    } yield ()

  // ── entry ────────────────────────────────────────────────────────────────────────────────────────────

  @execute
  def run(
      @named url: String = "ws://localhost:7000/ws",
      @named mode: String = "hub",
      @named count: Int = 3,
      @named closeBy: String = "client",
      @flag @longName("skip-close") skipClose: Boolean = false,
      @named closeStatus: Int = 1000,
      @named closeReason: Option[String],
      @named timeoutSeconds: Int = 15,
  ): Effect =
    for {
      _ <- ZIO.logInfo(s"client.start url=$url mode=$mode count=$count closeBy=$closeBy skipClose=$skipClose closeStatus=$closeStatus closeReason=$closeReason")
      _ <- ZIO
        .scoped {
          mode match {
            case "contained" => containedRun(url, count, closeBy, timeoutSeconds)
            case _           => hubRun(url, count, closeBy, skipClose, closeStatus, closeReason, timeoutSeconds)
          }
        }
        .provide(Client.default)
      _ <- ZIO.logInfo("client.scope.closed (Client torn down)")
      _ <- ZIO.logInfo("client.exit")
    } yield ()

}
