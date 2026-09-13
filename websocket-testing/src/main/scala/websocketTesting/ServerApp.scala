package websocketTesting

import java.nio.charset.StandardCharsets
import oxygen.cli.*
import oxygen.executable.*
import zio.*
import zio.http.*
import zio.http.ChannelEvent.{ExceptionCaught, Read, Registered, Unregistered, UserEvent, UserEventTriggered}

/**
  * `server` sub-app (`@execute`): one zio-http websocket app per route, each with different open/close
  * semantics, so the `client` commands can probe the hub against every way a connection can end.
  *
  * {{{
  *   route  | open                        | close
  *   -------|-----------------------------|-------------------------------------------------------------
  *   /ws/1  | greets                      | echoes; never closes on its own; `end` → shutdown (Netty 1000)
  *   /ws/2  | greets                      | echoes; after 3 messages → 4002 "quota reached"
  *   /ws/3  | says "not welcome"          | closes immediately → 1008 PolicyViolation "not allowed"
  *   /ws/4  | greets                      | echoes; `die` → the handler dies (a defect, no Close frame)
  *   /ws/5  | silent (no greeting)        | ignores everything; never closes
  *   /ws/6  | sends burst-1..10 at once   | then closes → 1000 "burst complete"
  * }}}
  *
  * `--timeout-seconds N` makes the server stop itself after N seconds: a self-imposed ceiling so a test run
  * can never leave a stray JVM behind, and it exercises clean server teardown for free.
  */
final case class ServerApp() extends CliApp[Any, Any] derives CompiledCliApp.DeriveSubApp {

  @execute
  def run(
      @named port: Int = 7000,
      @named timeoutSeconds: Option[Int],
  ): Effect = {
    val serve: URIO[Server, Unit] =
      timeoutSeconds match
        case Some(s) =>
          ZIO.logInfo(s"server.serving port=$port (self-timeout ${s}s)") *>
            Server.serve(ServerApp.routes).timeout(s.seconds) *>
            ZIO.logInfo("server.timeout -> stopping")
        case None =>
          ZIO.logInfo(s"server.serving port=$port (no self-timeout)") *>
            Server.serve(ServerApp.routes)

    serve.provide(
      ZLayer.succeed(Server.Config.default.port(port)),
      Server.live,
    ) *> ZIO.logInfo("server.exit")
  }

}
object ServerApp {

  private val config: WebSocketConfig =
    WebSocketConfig.default.forwardCloseFrames(true).forwardPongFrames(true)

  private def text(value: String): WebSocketChannelEvent =
    Read(WebSocketFrame.text(value))

  /** Server-side close with an explicit, typed status (literals are compile-time checked via `WebSocketCloseStatus(n)`). */
  private def closeWith(channel: WebSocketChannel, status: WebSocketCloseStatus, reason: Option[String]): Task[Unit] =
    channel.send(Read(WebSocketFrame.Close(status.code, reason))) *> channel.shutdown

  private def app(name: String)(handle: WebSocketChannel => Task[Unit]): WebSocketApp[Any] =
    Handler.webSocket { channel =>
      ZIO.logInfo(s"$name.channel.start") *> handle(channel) *> ZIO.logInfo(s"$name.channel.end")
    }.withConfig(config)

  /** Every event an app's `handle` didn't claim, logged the same way — exhaustive over `ChannelEvent` and `WebSocketFrame`, no catch-all. */
  private def defaultHandle(name: String): WebSocketChannelEvent => Task[Unit] = {
    case Registered                                      => ZIO.logDebug(s"$name.registered")
    case UserEventTriggered(UserEvent.HandshakeComplete) => ZIO.logDebug(s"$name.handshakeComplete (unhandled by this app)")
    case UserEventTriggered(UserEvent.HandshakeTimeout)  => ZIO.logWarning(s"$name.handshakeTimeout")
    case Read(text: WebSocketFrame.Text)                 => ZIO.logInfo(s"$name.received.unhandled.text : ${text.text} (isFinal=${text.isFinal})")
    case Read(binary: WebSocketFrame.Binary)             => ZIO.logInfo(s"$name.received.unhandled.binary : ${binary.bytes.length} bytes (isFinal=${binary.isFinal})")
    case Read(continuation: WebSocketFrame.Continuation) => ZIO.logInfo(s"$name.received.unhandled.continuation : ${continuation.buffer.length} bytes (isFinal=${continuation.isFinal})")
    case Read(WebSocketFrame.Ping)                       => ZIO.logDebug(s"$name.received.ping")
    case Read(WebSocketFrame.Pong)                       => ZIO.logDebug(s"$name.received.pong")
    case Read(WebSocketFrame.Close(status, reason))      => ZIO.logInfo(s"$name.received.close : status=$status reason=$reason")
    case ExceptionCaught(cause)                          => ZIO.logError(s"$name.exceptionCaught : ${cause.getMessage}")
    case Unregistered                                    => ZIO.logInfo(s"$name.unregistered")
  }

  private def receiveLoop(name: String, channel: WebSocketChannel)(handle: PartialFunction[WebSocketChannelEvent, Task[Unit]]): Task[Unit] =
    channel.receiveAll { event => handle.applyOrElse(event, defaultHandle(name)) }

  // =====| the apps |=====

  private val echoApp: WebSocketApp[Any] =
    app("ws1-echo") { channel =>
      receiveLoop("ws1-echo", channel) {
        case UserEventTriggered(UserEvent.HandshakeComplete) => channel.send(text("hello from /ws/1"))
        case Read(WebSocketFrame.Text("end"))                => ZIO.logInfo("ws1-echo.received.end -> channel.shutdown (SERVER terminates, Netty default 1000)") *> channel.shutdown
        case Read(WebSocketFrame.Text(value))                => channel.send(text(s"echo: $value"))
      }
    }

  private val quotaApp: WebSocketApp[Any] =
    app("ws2-quota") { channel =>
      Ref.make(0).flatMap { count =>
        receiveLoop("ws2-quota", channel) {
          case UserEventTriggered(UserEvent.HandshakeComplete) => channel.send(text("hello from /ws/2 (quota: 3 messages)"))
          case Read(WebSocketFrame.Text(value))                =>
            count.updateAndGet(_ + 1).flatMap { n =>
              if n < 3 then channel.send(text(s"echo: $value"))
              else channel.send(text(s"echo: $value")) *> ZIO.logInfo("ws2-quota.quota-reached -> close 4002") *> closeWith(channel, WebSocketCloseStatus(4002), Some("quota reached"))
            }
        }
      }
    }

  private val rejectApp: WebSocketApp[Any] =
    app("ws3-reject") { channel =>
      receiveLoop("ws3-reject", channel) {
        case UserEventTriggered(UserEvent.HandshakeComplete) =>
          channel.send(text("not welcome")) *>
            ZIO.logInfo("ws3-reject.rejecting -> close 1008") *>
            closeWith(channel, WebSocketCloseStatus.Protocol1xxx.PolicyViolation, Some("not allowed"))
      }
    }

  private val crashApp: WebSocketApp[Any] =
    app("ws4-crash") { channel =>
      receiveLoop("ws4-crash", channel) {
        case UserEventTriggered(UserEvent.HandshakeComplete) => channel.send(text("hello from /ws/4"))
        case Read(WebSocketFrame.Text("die"))                => ZIO.logWarning("ws4-crash.received.die -> dying (defect, no Close frame)") *> ZIO.dieMessage("ws4-crash: handler died on purpose")
        case Read(WebSocketFrame.Text(value))                => channel.send(text(s"echo: $value"))
      }
    }

  private val silentApp: WebSocketApp[Any] =
    app("ws5-silent") { channel =>
      receiveLoop("ws5-silent", channel) {
        case Read(WebSocketFrame.Text(value)) => ZIO.logInfo(s"ws5-silent.ignoring : $value")
      }
    }

  private val firehoseApp: WebSocketApp[Any] =
    app("ws6-firehose") { channel =>
      receiveLoop("ws6-firehose", channel) {
        case UserEventTriggered(UserEvent.HandshakeComplete) =>
          ZIO.foreachDiscard(1 to 10) { i => channel.send(text(s"burst-$i")) } *>
            // one deliberately FRAGMENTED message (non-final Text + final Continuation) to exercise reassembly
            channel.send(Read(WebSocketFrame.Text("burst-11-frag", false))) *>
            channel.send(Read(WebSocketFrame.Continuation(Chunk.fromArray("mented".getBytes(StandardCharsets.UTF_8)), true))) *>
            ZIO.logInfo("ws6-firehose.burst-sent (10 + 1 fragmented) -> close 1000") *>
            closeWith(channel, WebSocketCloseStatus.Protocol1xxx.NormalClosure, Some("burst complete"))
      }
    }

  val routes: Routes[Any, Response] =
    Routes(
      Method.GET / "ws" / "1" -> handler(echoApp.toResponse),
      Method.GET / "ws" / "2" -> handler(quotaApp.toResponse),
      Method.GET / "ws" / "3" -> handler(rejectApp.toResponse),
      Method.GET / "ws" / "4" -> handler(crashApp.toResponse),
      Method.GET / "ws" / "5" -> handler(silentApp.toResponse),
      Method.GET / "ws" / "6" -> handler(firehoseApp.toResponse),
    )

}
