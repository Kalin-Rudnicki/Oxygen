package oxygen.mcp.domain

import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import zio.*

/** `tools/list` — version-gate, then the (principal-filtered) tool listing from the provider. */
final class ToolsListHandler(provider: McpToolProvider.Applied, config: McpServer.Config) extends McpMethodHandler[ToolsListRequest, ToolsListResult] {

  override protected def handleRequest(in: ToolsListRequest): ZIO[Scope, McpError, ToolsListResult] =
    for {
      _ <- versionGate(config.supportedVersions, in._meta)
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
