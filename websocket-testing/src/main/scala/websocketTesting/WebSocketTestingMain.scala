package websocketTesting

import oxygen.executable.*

/**
  * Ephemeral prototype root app (OFF-658) — the `zio-http` websocket spike.
  *
  * Root CLI app with two sub-apps, one per side of a websocket connection:
  *   - `java -jar target/websocket-testing.jar client`
  *   - `java -jar target/websocket-testing.jar server`
  *
  * The sub-apps live in their own files ([[ClientApp]] / [[ServerApp]]) and use `@execute`.
  * For now they are walking-skeleton stubs that just print — the actual websocket wiring
  * (and the all-important `close`) lands on top of this scaffold.
  */
final case class WebSocketTestingMain() extends CliApp[Any, Any] derives CompiledCliApp.DeriveRootApp {

  @command
  def client: ClientApp = ClientApp()

  @command
  def server: ServerApp = ServerApp()

}
object WebSocketTestingMain extends CliApp.Executable[WebSocketTestingMain]
