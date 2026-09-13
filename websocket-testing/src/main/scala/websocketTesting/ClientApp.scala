package websocketTesting

import oxygen.cli.*
import oxygen.executable.*
import zio.*
import zio.http.*
import zio.http.ChannelEvent.{ExceptionCaught, Read, Registered, Unregistered, UserEvent, UserEventTriggered}

/**
  * `client` sub-app: one `@command` per scenario, each driving a [[WebSocketHub]] against the server route
  * whose open/close semantics it probes (see [[ServerApp]] for the route table).
  *
  * {{{
  *   command     | route  | what it probes
  *   ------------|--------|------------------------------------------------------------------------------
  *   echo        | /ws/1  | the happy path; CLIENT closes with --close-status / --close-reason
  *   server-end  | /ws/1  | SERVER closes on request; receiveStream ends by itself
  *   quota       | /ws/2  | SERVER closes mid-conversation with 4002; send-after-close fails Closed
  *   rejected    | /ws/3  | SERVER closes on open with 1008; receive1 after close fails Closed
  *   crash       | /ws/4  | the server handler dies with no Close frame → what does the hub report?
  *   silent      | /ws/5  | close() while a receive1 is BLOCKED — the blocked receive must resolve
  *   hang        | /ws/5  | drain while the harness kills the server → AbnormalClosure (1006) synthesized
  *   firehose    | /ws/6  | 10 messages then close: all delivered, in order, before the Closed sentinel
  *   contained   | /ws/1  | the step-1 baseline (everything inside the handler), kept as regression
  * }}}
  *
  * Every wait has a timeout (`--timeout-seconds` on the sub-app env). A hang is the finalizer-deadlock hazard
  * this ticket exists to solve, and a timeout turns it into a logged finding instead of a wedged JVM. Each
  * scenario runs inside its OWN `ZIO.scoped` (not the CliApp's outer scope) so teardown provably happens.
  */
final case class ClientApp() extends CliApp[Any, ClientApp.Ctx] derives CompiledCliApp.DeriveSubApp {
  import ClientApp.*

  def env(
      @named baseUrl: String = "ws://localhost:7000",
      @named timeoutSeconds: Int = 15,
  ): EnvLayer =
    ZLayer.succeed(Ctx(baseUrl, timeoutSeconds))

  // =====| shared runner |=====

  /** Connect a hub to `path`, run `script` under the ctx timeout inside our own scope, and log the teardown. */
  private def withHub(name: String, path: String)(script: WebSocketHub[String, String] => IO[WsError, Unit]): Effect =
    ZIO.serviceWithZIO[Ctx] { ctx =>
      ZIO.logInfo(s"$name.start : ${ctx.baseUrl}$path") *>
        ZIO
          .scoped {
            for {
              hub <- WebSocketHub.connect[String, String](s"${ctx.baseUrl}$path", WebSocketHub.Config.default)
              outcome <- script(hub).timeout(ctx.timeoutSeconds.seconds)
              _ <- outcome match
                case Some(_) => ZIO.logInfo(s"$name.script.done")
                case None    => ZIO.logError(s"$name.script.TIMEOUT after ${ctx.timeoutSeconds}s — POSSIBLE DEADLOCK")
              _ <- ZIO.logInfo(s"$name.scope.closing")
            } yield ()
          }
          .provide(Client.default) *>
        ZIO.logInfo(s"$name.scope.closed (Client torn down)") *>
        ZIO.logInfo(s"$name.exit")
    }

  private def messages(count: Int): Seq[String] =
    (1 to count).map { i => s"msg-$i" }

  // =====| scenarios |=====

  @command
  def echo(
      @named count: Int = 3,
      @named closeStatus: Int = 1000,
      @named closeReason: Option[String],
  ): Effect =
    ZIO.fromOption(WebSocketCloseStatus.fromCode(closeStatus)).orElseFail(WsError.InvalidCloseCode(closeStatus)).flatMap { status =>
      withHub("echo", "/ws/1") { hub =>
        for {
          greeting <- hub.receive1
          _ <- ZIO.logInfo(s"echo.greeting : $greeting")
          _ <- hub.sendAll(messages(count))
          echoes <- hub.receiveN(count)
          _ <- ZIO.logInfo(s"echo.receiveN($count) : ${echoes.mkString(", ")}")
          _ <- ZIO.logInfo(s"echo.close(${status.code} = $status, $closeReason) (CLIENT terminates)")
          _ <- hub.close(status, closeReason)
          info <- hub.awaitClosed
          _ <- ZIO.logInfo(s"echo.closeInfo : $info (expect status=None: we closed, the peer's reply isn't observed)")
        } yield ()
      }
    }

  @command("server-end")
  def serverEnd(@named count: Int = 3): Effect =
    withHub("server-end", "/ws/1") { hub =>
      for {
        greeting <- hub.receive1
        _ <- ZIO.logInfo(s"server-end.greeting : $greeting")
        _ <- hub.sendAll(messages(count))
        echoes <- hub.receiveN(count)
        _ <- ZIO.logInfo(s"server-end.receiveN($count) : ${echoes.mkString(", ")}")
        _ <- ZIO.logInfo("server-end.send : end (asking SERVER to terminate)")
        _ <- hub.send("end")
        _ <- hub.receiveStream.runForeach { m => ZIO.logInfo(s"server-end.stream : $m") }
        info <- hub.awaitClosed
        _ <- ZIO.logInfo(s"server-end.stream.ended; closeInfo : $info (expect NormalClosure / Bye)")
      } yield ()
    }

  @command
  def quota(): Effect =
    withHub("quota", "/ws/2") { hub =>
      for {
        greeting <- hub.receive1
        _ <- ZIO.logInfo(s"quota.greeting : $greeting")
        _ <- hub.sendAll(messages(3)) // exactly the quota: the server echoes the 3rd, then closes
        received <- hub.receiveStream.runCollect
        info <- hub.awaitClosed
        _ <- ZIO.logInfo(s"quota.received ${received.size} : ${received.mkString(", ")}; closeInfo : $info (expect Private4xxx(4002) / quota reached)")
        late <- hub.send("late").either
        _ <- ZIO.logInfo(s"quota.send-after-close : $late (expect Left(Closed))")
      } yield ()
    }

  @command
  def rejected(): Effect =
    withHub("rejected", "/ws/3") { hub =>
      for {
        first <- hub.receive1.either
        _ <- ZIO.logInfo(s"rejected.receive1 #1 : $first (expect Right(not welcome))")
        second <- hub.receive1.either
        _ <- ZIO.logInfo(s"rejected.receive1 #2 : $second (expect Left(Closed))")
        info <- hub.awaitClosed
        _ <- ZIO.logInfo(s"rejected.closeInfo : $info (expect PolicyViolation / not allowed)")
      } yield ()
    }

  @command
  def crash(): Effect =
    withHub("crash", "/ws/4") { hub =>
      for {
        greeting <- hub.receive1
        _ <- ZIO.logInfo(s"crash.greeting : $greeting")
        _ <- hub.send("die")
        rest <- hub.receiveStream.runCollect.either
        info <- hub.awaitClosed
        _ <- ZIO.logInfo(s"crash.after-die : stream=$rest; closeInfo : $info (what does a dead handler look like from here?)")
      } yield ()
    }

  @command
  def silent(@named waitSeconds: Int = 2): Effect =
    withHub("silent", "/ws/5") { hub =>
      for {
        fiber <- hub.receive1.fork
        _ <- ZIO.logInfo(s"silent : receive1 forked and BLOCKED (server never speaks); waiting ${waitSeconds}s, then close")
        _ <- Clock.sleep(waitSeconds.seconds)
        _ <- ZIO.logInfo("silent : close (CLIENT terminates) while receive1 is still blocked")
        _ <- hub.close
        exit <- fiber.await.timeout(3.seconds)
        _ <- ZIO.logInfo(s"silent : the blocked receive1 resolved to $exit (expect Some(Failure(Closed)); None would mean it is stuck)")
        info <- hub.awaitClosed
        _ <- ZIO.logInfo(s"silent.closeInfo : $info")
      } yield ()
    }

  @command
  def hang(@named waitSeconds: Int = 10): Effect =
    withHub("hang", "/ws/5") { hub =>
      for {
        _ <- ZIO.logInfo(s"hang : draining receiveStream for up to ${waitSeconds}s (kill the server meanwhile to probe abnormal closure)")
        outcome <- hub.receiveStream.runDrain.either.timeout(waitSeconds.seconds)
        closedNow <- hub.isClosed
        _ <- ZIO.logInfo(s"hang : outcome=$outcome isClosed=$closedNow")
        _ <- ZIO.when(closedNow) { hub.awaitClosed.flatMap { info => ZIO.logInfo(s"hang.closeInfo : $info (expect AbnormalClosure when the server was killed)") } }
      } yield ()
    }

  @command
  def firehose(): Effect =
    withHub("firehose", "/ws/6") { hub =>
      for {
        received <- hub.receiveStream.runCollect
        info <- hub.awaitClosed
        _ <- ZIO.logInfo(s"firehose.received ${received.size} : ${received.mkString(", ")}; closeInfo : $info (expect 10 in order, then NormalClosure / burst complete)")
      } yield ()
    }

  @command
  def probe(
      @named rounds: Int = 20,
      @named intervalMillis: Int = 500,
  ): Effect =
    withHub("probe", "/ws/1") { hub =>
      for {
        greeting <- hub.receive1
        _ <- ZIO.logInfo(s"probe.greeting : $greeting; now ${rounds}x (send ping → await echo 1s) every ${intervalMillis}ms — kill the server meanwhile")
        _ <- probeLoop(hub, 1, rounds, intervalMillis.millis)
        info <- hub.awaitClosed.timeout(1.second)
        _ <- ZIO.logInfo(s"probe.closeInfo : $info")
      } yield ()
    }

  /** One send/echo round per tick until the hub reports closed, so the exact transition is visible. */
  private def probeLoop(hub: WebSocketHub[String, String], round: Int, rounds: Int, interval: Duration): UIO[Unit] =
    if round > rounds then ZIO.logInfo("probe : all rounds done, server still answering")
    else
      for {
        sent <- hub.send(s"ping-$round").either
        echo <- hub.receive1.either.timeout(1.second)
        closedNow <- hub.isClosed
        _ <- ZIO.logInfo(s"probe round $round : send=$sent echo=$echo isClosed=$closedNow")
        _ <-
          if closedNow then ZIO.logInfo(s"probe : hub is closed after round $round — stopping")
          else Clock.sleep(interval) *> probeLoop(hub, round + 1, rounds, interval)
      } yield ()

  // =====| step-1 baseline: contained mode (everything inside the handler) |=====

  @command
  def contained(
      @named count: Int = 3,
      @named closeBy: String = "client",
  ): Effect =
    ZIO.serviceWithZIO[Ctx] { ctx =>
      ZIO.logInfo(s"contained.start : ${ctx.baseUrl}/ws/1 count=$count closeBy=$closeBy") *>
        ZIO.scoped { containedRun(s"${ctx.baseUrl}/ws/1", count, closeBy, ctx.timeoutSeconds) }.provide(Client.default) *>
        ZIO.logInfo("contained.scope.closed (Client torn down)") *>
        ZIO.logInfo("contained.exit")
    }

  /** The scripted conversation, run as a child fiber of the handler once the handshake is complete. */
  private def containedScript(channel: WebSocketChannel, ready: Promise[Nothing, Unit], count: Int, closeBy: String): Task[Unit] =
    for {
      _ <- ready.await.timeoutFail(new RuntimeException("timed out waiting for handshake"))(5.seconds)
      _ <- ZIO.foreachDiscard(1 to count) { i =>
        ZIO.logInfo(s"client.send : msg-$i") *>
          channel.send(Read(WebSocketFrame.text(s"msg-$i"))) *>
          Clock.sleep(100.millis)
      }
      _ <- closeBy match
        case "server" =>
          ZIO.logInfo("client.send : end (asking SERVER to terminate)") *>
            channel.send(Read(WebSocketFrame.text("end")))
        case _ =>
          ZIO.logInfo("client.channel.shutdown (CLIENT terminates)") *>
            channel.shutdown
    } yield ()

  private def containedApp(done: Promise[Nothing, Unit], count: Int, closeBy: String): WebSocketApp[Any] =
    Handler.webSocket { channel =>
      for {
        _ <- ZIO.logInfo("client.channel.start")
        ready <- Promise.make[Nothing, Unit]
        scriptFiber <- containedScript(channel, ready, count, closeBy).fork
        // `receiveAll` is the main loop: it returns once the channel is Unregistered (or an exception is caught)
        _ <- channel.receiveAll {
          case Registered                                      => ZIO.logInfo("client.registered")
          case UserEventTriggered(UserEvent.HandshakeComplete) => ZIO.logInfo("client.handshakeComplete") *> ready.succeed(())
          case UserEventTriggered(UserEvent.HandshakeTimeout)  => ZIO.logError("client.handshakeTimeout")
          case Read(text: WebSocketFrame.Text)                 => ZIO.logInfo(s"client.received.text : ${text.text} (isFinal=${text.isFinal})")
          case Read(binary: WebSocketFrame.Binary)             => ZIO.logInfo(s"client.received.binary : ${binary.bytes.length} bytes (isFinal=${binary.isFinal})")
          case Read(continuation: WebSocketFrame.Continuation) => ZIO.logInfo(s"client.received.continuation : ${continuation.buffer.length} bytes (isFinal=${continuation.isFinal})")
          case Read(WebSocketFrame.Ping)                       => ZIO.logInfo("client.received.ping")
          case Read(WebSocketFrame.Pong)                       => ZIO.logInfo("client.received.pong")
          case Read(WebSocketFrame.Close(status, reason))      => ZIO.logInfo(s"client.received.close : status=$status reason=$reason")
          case ExceptionCaught(cause)                          => ZIO.logError(s"client.exceptionCaught : ${cause.getMessage}")
          case Unregistered                                    => ZIO.logInfo("client.unregistered (channel closed)")
        }
        _ <- ZIO.logInfo("client.channel.receiveAll.ended")
        scriptExit <- scriptFiber.await.timeout(2.seconds)
        _ <- scriptExit match
          case Some(Exit.Success(_))     => ZIO.logInfo("client.script.done")
          case Some(Exit.Failure(cause)) => ZIO.logErrorCause("client.script.failed", cause)
          case None                      => ZIO.logError("client.script.TIMEOUT (still running after channel closed)")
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
      _ <- finished match
        case Some(_) => ZIO.logInfo("client.handler.done")
        case None    => ZIO.logError(s"client.handler.TIMEOUT after ${timeoutSeconds}s — POSSIBLE DEADLOCK")
      _ <- ZIO.logInfo("client.scope.closing")
    } yield ()

}
object ClientApp {

  final case class Ctx(
      baseUrl: String,
      timeoutSeconds: Int,
  )

}
