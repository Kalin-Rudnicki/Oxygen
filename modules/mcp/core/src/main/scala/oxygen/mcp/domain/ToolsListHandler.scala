package oxygen.mcp.domain

import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import oxygen.mcp.typeclass.*
import zio.*

/** `tools/list` — version-gate, then the (principal-filtered) tool listing from the provider. */
final class ToolsListHandler(provider: McpToolProvider.Applied, config: McpServer.Config) extends McpMethodHandler {

  override protected type TypedIn = ToolsListRequest
  override protected type TypedOut = ToolsListResult

  override protected val requestCodec: McpRequestCodec[ToolsListRequest] = summon
  override protected val responseCodec: McpResponseCodec[ToolsListResult] = summon

  override protected def handleRequest(in: ToolsListRequest): ZIO[Scope, McpError, ToolsListResult] =
    for {
      _ <- config.versionGateFail(in._meta)
      tools <- provider.listTools(in.principal)
    } yield ToolsListResult(
      in.id,
      API.response.ListToolsResponse(
        resultType = API.response.ResultType.Complete,
        tools = tools.map(_.tool),
        nextCursor = None,
        ttlMs = config.listTtlMs,
        cacheScope = config.cacheScope,
      ),
    )

}
