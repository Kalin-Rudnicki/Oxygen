package websocketTesting

import oxygen.executable.*
import zio.*

/** `server` sub-app (`@execute`). Walking-skeleton stub — just prints. */
final case class ServerApp() extends CliApp[Any, Any] derives CompiledCliApp.DeriveSubApp {

  @execute
  def run(): Effect =
    Console.printLine("hello server")

}
