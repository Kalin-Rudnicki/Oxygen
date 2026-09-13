package websocketTesting

import oxygen.executable.*
import zio.*

/** `client` sub-app (`@execute`). Walking-skeleton stub — just prints. */
final case class ClientApp() extends CliApp[Any, Any] derives CompiledCliApp.DeriveSubApp {

  @execute
  def run(): Effect =
    Console.printLine("hello client")

}
