package oxygen.mcp.domain

import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import zio.*

/** `server/discover` — the stateless init handshake: advertise the supported versions + server info. No version gate. */
final class ServerDiscoverHandler(config: McpServer.Config) extends McpMethodHandler[ServerDiscoverRequest, ServerDiscoverResult] {

  override protected def handleRequest(in: ServerDiscoverRequest): ZIO[Scope, McpError, ServerDiscoverResult] =
    ZIO.succeed {
      ServerDiscoverResult(
        in.id,
        API.response.ServerDiscoverResponse(
          resultType = API.response.ResultType.Complete,
          supportedVersions = config.supportedVersions,
          capabilities = config.capabilities,
          instructions = config.instructions,
          serverInfo = config.serverInfo,
          ttlMs = config.discoverTtlMs,
          cacheScope = config.cacheScope,
        ),
      )
    }

}
