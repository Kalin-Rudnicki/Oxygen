package websocketTesting

import oxygen.cli.*
import oxygen.executable.*
import oxygen.http.client.{Client, DeriveClient}
import oxygen.http.websocket.*
import oxygen.http.websocket.WebSocketEvent.*
import websocketTesting.WebSocketTestingApi.TestError
import zio.*
import zio.http.{Client as ZClient, *}
import zio.http.ChannelEvent.Read

/**
  * `client` sub-app: one `@command` per scenario, each driving the DERIVED [[WebSocketTestingApi]] client
  * (`DeriveClient`) against the server route whose open/close semantics it probes (route table on the trait).
  *
  * {{{
  *   command     | route    | what it probes
  *   ------------|----------|------------------------------------------------------------------------------
  *   echo        | /ws/1    | the happy path; CLIENT closes with --close-status / --close-reason
  *   server-end  | /ws/1    | SERVER closes on request; receiveStream ends by itself
  *   quota       | /ws/2    | the handler FAILS with a typed error → `handle` fails with the decoded TestError
  *   rejected    | /ws/3    | init FAILS with a typed error → 1008 + decodable reason, before any message
  *   crash       | /ws/4    | the handler dies → the derivation closes 1011 (no more zombies)
  *   silent      | /ws/5    | close() while a receive1 is BLOCKED — the blocked receive must resolve
  *   hang        | /ws/5    | drain while the harness kills the server → AbnormalClosure (1006) synthesized
  *   firehose    | /ws/6    | 10 messages then an explicit close with a reason
  *   greet       | /ws/7/%  | path + query params travel through the derived handshake request
  *   returns     | /ws/8    | the handler returns without closing → the derivation closes 1000
  *   bytes       | /ws/9    | binary messages both ways (Chunk[Byte] codec)
  *   fragments   | /ws/10   | a fragmented server message received as a stream of parts
  *   contained   | /ws/1    | the step-1 baseline (raw channel, everything inside the handler), kept as regression
  * }}}
  *
  * Every wait has a timeout (`--timeout-seconds` on the sub-app env). A hang is the finalizer-deadlock hazard
  * this ticket exists to solve, and a timeout turns it into a logged finding instead of a wedged JVM. Each
  * scenario runs inside its OWN `ZIO.scoped` (not the CliApp's outer scope) so teardown provably happens.
  */
final case class ClientApp() extends CliApp[Any, ClientApp.Ctx] derives CompiledCliApp.DeriveSubApp {
  import ClientApp.*

  def env(
      @named baseUrl: String = "http://localhost:7000",
      @named timeoutSeconds: Int = 15,
  ): EnvLayer =
    ZLayer.succeed(Ctx(baseUrl, timeoutSeconds))

  // =====| shared runner |=====

  private def apiLayer(ctx: Ctx): TaskLayer[WebSocketTestingApi] =
    Client.Config.layer(ctx.baseUrl) >>> Client.layer.default >>> DeriveClient.clientLayer[WebSocketTestingApi]

  /** Run `script` against the derived api under the ctx timeout inside our own scope, and log the teardown. */
  private def withApi(name: String)(script: WebSocketTestingApi => ZIO[Scope, Throwable, Unit]): Effect =
    ZIO.serviceWithZIO[Ctx] { ctx =>
      ZIO.logInfo(s"$name.start : ${ctx.baseUrl}") *>
        ZIO
          .scoped {
            for {
              api <- ZIO.service[WebSocketTestingApi]
              outcome <- script(api).timeout(ctx.timeoutSeconds.seconds)
              _ <- outcome match
                case Some(_) => ZIO.logInfo(s"$name.script.done")
                case None    => ZIO.logError(s"$name.script.TIMEOUT after ${ctx.timeoutSeconds}s — POSSIBLE DEADLOCK")
              _ <- ZIO.logInfo(s"$name.scope.closing")
            } yield ()
          }
          .provideSomeLayer[Ctx](apiLayer(ctx)) *>
        ZIO.logInfo(s"$name.scope.closed (Client torn down)") *>
        ZIO.logInfo(s"$name.exit")
    }

  /** The common shape: connect a `String`/`String` route and script its hub. */
  private def withHub(name: String)(select: WebSocketTestingApi => WebSocket[?, String, String])(script: WebSocketHub[String, String] => IO[WebSocketError, Unit]): Effect =
    withApi(name) { api => select(api).client.hub.flatMap(script) }

  private def messages(count: Int): Seq[String] =
    (1 to count).map { i => s"msg-$i" }

  // =====| scenarios |=====

  @command
  def echo(
      @named count: Int = 3,
      @named closeStatus: Int = 1000,
      @named closeReason: Option[String],
  ): Effect =
    ZIO.fromOption(WebSocketCloseStatus.fromCode(closeStatus)).orElseFail(WebSocketError.InvalidCloseCode(closeStatus)).flatMap { status =>
      withHub("echo")(_.echo()) { hub =>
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
    withHub("server-end")(_.echo()) { hub =>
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
        _ <- ZIO.logInfo(s"server-end.stream.ended; closeInfo : $info (expect NormalClosure, no reason: the handler closed)")
      } yield ()
    }

  @command
  def quota(): Effect =
    withApi("quota") { api =>
      api
        .quota()
        .client
        .handle { hub =>
          for {
            greeting <- hub.receive1
            _ <- ZIO.logInfo(s"quota.greeting : $greeting")
            _ <- hub.sendAll(messages(3)) // exactly the quota: the server echoes the 3rd, then fails QuotaReached
            received <- hub.receiveStream.runCollect
            info <- hub.awaitClosed
            _ <- ZIO.logInfo(s"quota.received ${received.size} : ${received.mkString(", ")}; closeInfo : $info (expect 4002 + json reason)")
            late <- hub.send("late").either
            _ <- ZIO.logInfo(s"quota.send-after-close : $late (expect Left(Closed))")
          } yield ()
        }
        .foldZIO(
          {
            case error: TestError      => ZIO.logInfo(s"quota.handle failed with the DECODED typed error : $error (expect QuotaReached(3))")
            case error: WebSocketError => ZIO.logError(s"quota.handle failed with a websocket error : ${error.getMessage}")
          },
          _ => ZIO.logError("quota.handle SUCCEEDED (expected it to fail with QuotaReached)"),
        )
    }

  @command
  def rejected(): Effect =
    withApi("rejected") { api =>
      api
        .rejected()
        .client
        .handle { hub =>
          for {
            first <- hub.receive1.either
            _ <- ZIO.logInfo(s"rejected.receive1 : $first (expect Left(Closed): init failed before any message)")
            info <- hub.awaitClosed
            _ <- ZIO.logInfo(s"rejected.closeInfo : $info (expect 1008 + json reason)")
          } yield ()
        }
        .foldZIO(
          {
            case error: TestError      => ZIO.logInfo(s"rejected.handle failed with the DECODED typed error : $error (expect NotAllowed(not allowed))")
            case error: WebSocketError => ZIO.logError(s"rejected.handle failed with a websocket error : ${error.getMessage}")
          },
          _ => ZIO.logError("rejected.handle SUCCEEDED (expected it to fail with NotAllowed)"),
        )
    }

  @command
  def crash(): Effect =
    withHub("crash")(_.crash()) { hub =>
      for {
        greeting <- hub.receive1
        _ <- ZIO.logInfo(s"crash.greeting : $greeting")
        _ <- hub.send("die")
        rest <- hub.receiveStream.runCollect.either
        info <- hub.awaitClosed
        _ <- ZIO.logInfo(s"crash.after-die : stream=$rest; closeInfo : $info (expect InternalServerError 1011 / internal error — no zombie)")
      } yield ()
    }

  @command
  def silent(@named waitSeconds: Int = 2): Effect =
    withHub("silent")(_.silent()) { hub =>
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
    withHub("hang")(_.silent()) { hub =>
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
    withHub("firehose")(_.firehose()) { hub =>
      for {
        received <- hub.receiveStream.runCollect
        info <- hub.awaitClosed
        _ <- ZIO.logInfo(s"firehose.received ${received.size} : ${received.mkString(", ")}; closeInfo : $info (expect 10 in order, then NormalClosure / burst complete)")
      } yield ()
    }

  @command
  def greet(
      @named name: String = "kalin",
      @named greeting: Option[String],
  ): Effect =
    withHub("greet")(_.greet(name, greeting)) { hub =>
      for {
        hello <- hub.receive1
        _ <- ZIO.logInfo(s"greet.greeting : $hello (expect '${greeting.getOrElse("hello")}, $name' — path + query went through the derived request)")
        _ <- hub.send("one")
        echo <- hub.receive1
        _ <- ZIO.logInfo(s"greet.echo : $echo")
        _ <- hub.send("end")
        info <- hub.awaitClosed
        _ <- ZIO.logInfo(s"greet.closeInfo : $info")
      } yield ()
    }

  @command
  def returns(): Effect =
    withHub("returns")(_.returns()) { hub =>
      for {
        bye <- hub.receive1
        _ <- ZIO.logInfo(s"returns.received : $bye")
        rest <- hub.receiveStream.runCollect
        info <- hub.awaitClosed
        _ <- ZIO.logInfo(s"returns.after : rest=$rest; closeInfo : $info (expect NormalClosure 1000: the derivation closed for the handler)")
      } yield ()
    }

  @command
  def bytes(): Effect =
    withApi("bytes") { api =>
      api.bytes().client.hub.flatMap { hub =>
        val payload: Chunk[Byte] = Chunk.fromArray(Array[Byte](1, 2, 3, 4, 5))
        for {
          _ <- hub.send(payload)
          back <- hub.receive1
          _ <- ZIO.logInfo(s"bytes.sent ${payload.toList} received ${back.toList} (expect reversed)")
          _ <- hub.close
          info <- hub.awaitClosed
          _ <- ZIO.logInfo(s"bytes.closeInfo : $info")
        } yield ()
      }
    }

  @command
  def fragments(): Effect =
    withApi("fragments") { api =>
      api.fragments().client.hub.flatMap { hub =>
        for {
          _ <- hub.send("go")
          parts <- hub.receive1
          collected <- parts.runCollect
          _ <- ZIO.logInfo(s"fragments.received ${collected.size} parts : ${collected.mkString("")} (expect 3 parts: part-1|part-2|part-3)")
          info <- hub.awaitClosed
          _ <- ZIO.logInfo(s"fragments.closeInfo : $info")
        } yield ()
      }
    }

  // =====| step-1 baseline: contained mode (raw channel, everything inside the handler) |=====

  @command
  def contained(
      @named count: Int = 3,
      @named closeBy: String = "client",
  ): Effect =
    ZIO.serviceWithZIO[Ctx] { ctx =>
      ZIO.logInfo(s"contained.start : ${ctx.baseUrl}/ws/1 count=$count closeBy=$closeBy") *>
        ZIO.scoped { containedRun(s"${ctx.baseUrl}/ws/1", count, closeBy, ctx.timeoutSeconds) }.provide(ZClient.default) *>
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
        // the typed event stream is the main loop: it ends once the channel is Unregistered (or an exception is caught)
        _ <- WebSocketEvent.events(channel).runForeach {
          case Registered                        => ZIO.logInfo("client.registered")
          case HandshakeComplete                 => ZIO.logInfo("client.handshakeComplete") *> ready.succeed(())
          case HandshakeTimeout                  => ZIO.logError("client.handshakeTimeout")
          case Ping                              => ZIO.logInfo("client.received.ping")
          case Pong                              => ZIO.logInfo("client.received.pong")
          case Close(status, reason)             => ZIO.logInfo(s"client.received.close : status=$status reason=$reason")
          case ExceptionCaught(cause)            => ZIO.logError(s"client.exceptionCaught : ${cause.getMessage}")
          case Unregistered                      => ZIO.logInfo("client.unregistered (channel closed)")
          case Data(RichData.ConstText(text))    => ZIO.logInfo(s"client.received.text : $text")
          case Data(RichData.ConstBinary(bytes)) => ZIO.logInfo(s"client.received.binary : ${bytes.length} bytes")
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
    }.withConfig(WebSocketHub.webSocketConfig)

  private def containedRun(url: String, count: Int, closeBy: String, timeoutSeconds: Int): ZIO[ZClient & Scope, Throwable, Unit] =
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
