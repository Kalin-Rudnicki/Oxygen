package oxygen.mcp.domain

import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import zio.*

/**
  * One hosted MCP tool: its advertised metadata ([[oxygen.mcp.api.model.response.Tool]]) plus a handler that runs a `tools/call`.
  *
  * A successful call yields an [[McpToolResult]] — which, for a derived tool's typed error `E`, is by
  * default an `isError` result the model can self-correct from ([[McpToolResponseSchema.Failure]]). The
  * `handle` effect channel fails with an [[McpError]] only for a *protocol* failure — an argument-decode
  * error, or an error a consumer's custom `Failure` mapped into one (e.g. an auth error the HTTP layer
  * turns into a `401` + `WWW-Authenticate`).
  */
final case class McpTool[Api](
    tool: API.response.Tool,
    authType: ToolAuthType,
    handle: Api => McpToolInput => ZIO[Scope, McpError, McpToolResult],
) {

  /** Bind the API impl, yielding an api-erased tool the server can host alongside others. */
  def apply(api: Api): AppliedMcpTool =
    AppliedMcpTool(tool, authType, handle(api))

}
