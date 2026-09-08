package oxygen.mcp.api.model

import oxygen.predef.core.*

/**
  * The JSON-RPC methods of the MCP `2026-07-28` protocol we support — models only (no wire parsing /
  * codecs). Each leaf carries its canonical `method` name exactly as it appears on the wire.
  *
  * Scoped to the supported surface: init (`server/discover`) + tools (`tools/list`, `tools/call`).
  * Resources / prompts / completion / subscriptions / sampling / roots / notifications are out of scope.
  */
sealed abstract class McpMethod(final val method: String) derives StrictEnum {
  override final def toString: String = method
}
object McpMethod {

  case object ServerDiscover extends McpMethod("server/discover")
  case object ToolsList extends McpMethod("tools/list")
  case object ToolsCall extends McpMethod("tools/call")

}
