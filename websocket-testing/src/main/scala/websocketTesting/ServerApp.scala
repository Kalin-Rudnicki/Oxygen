package websocketTesting

import oxygen.cli.*
import oxygen.executable.*
import zio.*
import zio.http.*
import zio.http.ChannelEvent.{ExceptionCaught, Read, Unregistered, UserEvent, UserEventTriggered}

/**
  * `server` sub-app (`@execute`): a zio-http websocket echo server — the "well-contained" half.
  *
  *   - `GET /ws` upgrades to a websocket.
  *   - On handshake: greets the client.
  *   - Text `end` → the SERVER terminates the connection (`channel.shutdown`).
  *   - Any other text → echoed back as `echo: <text>`.
  *
  * `--timeout-seconds N` makes the server stop itself after N seconds: a self-imposed ceiling so a test
  * run can never leave a stray JVM behind, and it exercises clean server teardown for free.
  */
final case class ServerApp() extends CliApp[Any, Any] derives CompiledCliApp.DeriveSubApp {

  private val socketApp: WebSocketApp[Any] =
    Handler.webSocket { channel =>
      ZIO.logInfo("server.channel.start") *>
        channel.receiveAll {
          case UserEventTriggered(UserEvent.HandshakeComplete) =>
            ZIO.logInfo("server.handshakeComplete") *>
              channel.send(Read(WebSocketFrame.text("hello from server")))
          case Read(WebSocketFrame.Text("end")) =>
            ZIO.logInfo("server.received.end -> channel.shutdown (SERVER terminates)") *>
              channel.shutdown
          case Read(WebSocketFrame.Text(text)) =>
            ZIO.logInfo(s"server.received.text : $text") *>
              channel.send(Read(WebSocketFrame.text(s"echo: $text")))
          case Read(WebSocketFrame.Close(status, reason)) =>
            ZIO.logInfo(s"server.received.close : status=$status reason=$reason")
          case ExceptionCaught(cause) =>
            ZIO.logError(s"server.exceptionCaught : ${cause.getMessage}")
          case Unregistered =>
            ZIO.logInfo("server.unregistered (channel closed)")
          case other =>
            ZIO.logInfo(s"server.received.other : $other")
        } *>
        ZIO.logInfo("server.channel.end")
    }.withConfig(WebSocketConfig.default.forwardCloseFrames(true).forwardPongFrames(true))

  private val routes: Routes[Any, Response] =
    Routes(
      Method.GET / "ws" -> handler(socketApp.toResponse),
    )

  @execute
  def run(
      @named port: Int = 7000,
      @named timeoutSeconds: Option[Int],
  ): Effect = {
    val serve: URIO[Server, Unit] =
      timeoutSeconds match {
        case Some(s) =>
          ZIO.logInfo(s"server.serving port=$port (self-timeout ${s}s)") *>
            Server.serve(routes).timeout(s.seconds) *>
            ZIO.logInfo("server.timeout -> stopping")
        case None =>
          ZIO.logInfo(s"server.serving port=$port (no self-timeout)") *>
            Server.serve(routes)
      }

    serve.provide(
      ZLayer.succeed(Server.Config.default.port(port)),
      Server.live,
    ) *> ZIO.logInfo("server.exit")
  }

}
