package oxygen.mcp.domain

import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import zio.*

/**
  * The stateless MCP JSON-RPC dispatcher (MCP `2026-07-28`). It is nothing more than a collection of
  * per-method [[McpMethodHandler]]s (routed by an [[McpRequestHandler]]) plus the conversion of a domain
  * [[McpError]] into the "special outer layer" ([[McpError.SpecialKind]]) the transport surfaces as
  * `401`/`403` — every other (protocol) error is folded into a successful JSON-RPC error body.
  *
  * Deliberately transport-neutral and auth-free: **no** token validation or tool-visibility logic lives
  * here (that is the tool-provider's / HTTP layer's job); the dispatcher only threads an already-resolved
  * principal into each handler.
  */
final class McpServer(requestHandler: McpRequestHandler) {

  /** Dispatch a request into the response envelope; only auth ([[McpError.SpecialKind]]) errors escape. */
  def dispatch(request: API.request.RootServerRequest, principal: Option[McpPrincipal]): ZIO[Scope, McpError.SpecialKind, API.response.RootServerResponse] =
    requestHandler.safeHandle(request, principal)

}
object McpServer {

  /** Assemble the server from its config + an applied tool provider (wiring the supported method handlers). */
  def build(config: Config, provider: McpToolProvider.Applied): McpServer =
    McpServer(
      McpRequestHandler.of(
        ServerDiscoverHandler(config),
        ToolsListHandler(provider, config),
        ToolsCallHandler(provider, config),
      ),
    )

  val appliedLayer: URLayer[McpToolProvider.Applied & McpServer.Config, McpServer] =
    ZLayer.fromFunction { (config: McpServer.Config, provider: McpToolProvider.Applied) => McpServer.build(config, provider) }

  val layer: RLayer[AppliedMcpTools & McpToolProvider & McpServer.Config, McpServer] =
    McpToolProvider.appliedLayer >>> appliedLayer

  /**
    * Static server configuration: the protocol versions it speaks, what it advertises on
    * `server/discover`, and the caching hints stamped on `discover`/`list` results.
    */
  final case class Config( // TODO (KR) : have these be extracted from the provided services
      supportedVersions: List[API.ProtocolVersion],
      capabilities: API.response.ServerCapabilities,
      serverInfo: Option[API.Implementation],
      instructions: Option[String],
      discoverTtlMs: Long,
      listTtlMs: Long,
      cacheScope: API.response.CacheScope,
  ) {

    /** Reject a request whose negotiated protocol version this server does not speak. */
    def versionGateFail(meta: API.request.RequestMeta): IO[McpError, Unit] =
      if supportedVersions.contains(meta.protocolVersion) then ZIO.unit
      else ZIO.fail { McpError.UnsupportedProtocolVersion(meta.protocolVersion, supportedVersions) }

  }

}
