package oxygen.mcp.domain

import oxygen.core.typeclass.StrictEnum
import oxygen.mcp.api.model.McpMethod
import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import oxygen.predef.core.*
import zio.*

/**
  * The stateless MCP JSON-RPC dispatcher (MCP `2026-07-28`). It is nothing more than a collection of
  * per-method [[McpMethodHandler]]s (keyed by [[McpMethod]]) plus the conversion of a domain [[McpError]]
  * into the "special outer layer" ([[McpError.SpecialKind]]) the transport surfaces as `401`/`403` — every
  * other (protocol) error is folded into a successful JSON-RPC error body.
  *
  * Deliberately transport-neutral and auth-free: **no** token validation or tool-visibility logic lives
  * here (that is the tool-provider's / HTTP layer's job); the dispatcher only threads an already-resolved
  * principal into each handler.
  */
final class McpServer(handlers: Map[McpMethod, McpMethodHandler[?, ?]]) {

  /** Dispatch a request into the response envelope; only auth ([[McpError.SpecialKind]]) errors escape. */
  def dispatch(request: API.request.RootServerRequest, principal: Option[McpPrincipal]): ZIO[Scope, McpError.SpecialKind, API.response.RootServerResponse] =
    McpServer.safe(request.id.getOrElse(API.RequestId.unknown)) {
      StrictEnum[McpMethod].decodeOption(request.method).flatMap(handlers.get) match {
        case Some(handler) => handler.handle(request, principal)
        case None          => ZIO.fail { McpError.MethodNotFound(request.method) }
      }
    }

}
object McpServer {

  /** Assemble the server from its config + an applied tool provider (wiring the supported method handlers). */
  def build(config: Config, provider: McpToolProvider.Applied): McpServer =
    McpServer(
      List[McpMethodHandler[?, ?]](
        ServerDiscoverHandler(config),
        ToolsListHandler(provider, config),
        ToolsCallHandler(provider, config),
      ).map { h => (h.method, h) }.toMap,
    )

  /**
    * Collapse a dispatch effect's `McpError` channel to only [[McpError.SpecialKind]] (auth errors the HTTP
    * layer surfaces as `401`/`403`): a [[McpError.ProtocolKind]] error becomes a **successful**
    * [[API.response.RootServerResponse]] — the JSON-RPC error body (HTTP `200`) echoing the request `id` —
    * while a defect is caught here (the single defect boundary) and reported as an `InternalError` protocol
    * error (also rendered into the body).
    */
  def safe(id: API.RequestId)(effect: ZIO[Scope, McpError, API.response.RootServerResponse]): ZIO[Scope, McpError.SpecialKind, API.response.RootServerResponse] =
    effect
      .catchAllCause { cause =>
        cause.failureOption match {
          case Some(mcpError) => ZIO.fail { mcpError }
          case None           =>
            cause.defects.headOption match {
              case Some(defect) => ZIO.fail { McpError.InternalError(defect.safeGetMessage.some) }
              case None         => ZIO.fail { McpError.InternalError(None) }
            }
        }
      }
      .catchAll {
        case protocol: McpError.ProtocolKind => ZIO.succeed { McpCodec.renderResponse(id, protocol) }
        case special: McpError.SpecialKind   => ZIO.fail { special }
      }

  val appliedLayer: URLayer[McpToolProvider.Applied & McpServer.Config, McpServer] =
    ZLayer.fromFunction { (config: McpServer.Config, provider: McpToolProvider.Applied) => McpServer.build(config, provider) }

  val layer: RLayer[AppliedMcpTools & McpToolProvider & McpServer.Config, McpServer] =
    McpToolProvider.appliedLayer >>> appliedLayer

  /**
    * Static server configuration: the protocol versions it speaks, what it advertises on
    * `server/discover`, and the caching hints stamped on `discover`/`list` results.
    */
  final case class Config(
      supportedVersions: List[API.ProtocolVersion],
      capabilities: API.response.ServerCapabilities,
      serverInfo: Option[API.Implementation],
      instructions: Option[String],
      discoverTtlMs: Long,
      listTtlMs: Long,
      cacheScope: API.response.CacheScope,
  )

}
