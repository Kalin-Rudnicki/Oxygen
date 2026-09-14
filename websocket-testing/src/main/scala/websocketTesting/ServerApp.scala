package websocketTesting

import oxygen.cli.*
import oxygen.executable.*
import oxygen.http.server.*
import zio.*

/**
  * `server` sub-app (`@execute`): serves [[WebSocketTestingApi]] through the normal oxygen-http endpoint
  * derivation (`DeriveEndpoints` → `Endpoints` → `CompiledEndpoints` → `Server`), so the websocket routes are
  * real endpoints in the endpoint tree — see [[WebSocketTestingApi]] for the route table.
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
    val serve: RIO[Server & Server.Config & CompiledEndpoints, Unit] =
      ZIO.scoped {
        Server.serve *> {
          timeoutSeconds match
            case Some(s) => ZIO.logInfo(s"server.serving port=$port (self-timeout ${s}s)") *> ZIO.sleep(s.seconds) *> ZIO.logInfo("server.timeout -> stopping")
            case None    => ZIO.logInfo(s"server.serving port=$port (no self-timeout)") *> ZIO.never
        }
      }

    serve.provide(
      ZLayer.succeed(LiveWebSocketTestingApi()),
      ServerApp.endpoints.toLayer,
      ZLayer.succeed(CompiledMiddlewares.empty),
      CompiledEndpoints.layer,
      Server.Config.defaultLayer,
      Server.layer.simple(port),
    ) *> ZIO.logInfo("server.exit")
  }

}
object ServerApp {

  given DeriveEndpoints[WebSocketTestingApi] = DeriveEndpoints.derived

  val endpoints: Endpoints[WebSocketTestingApi] =
    Endpoints.empty.add[WebSocketTestingApi]

}
