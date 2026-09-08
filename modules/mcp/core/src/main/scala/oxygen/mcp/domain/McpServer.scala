package oxygen.mcp.domain

import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import oxygen.predef.core.*
import zio.*

/**
  * The stateless MCP JSON-RPC dispatcher (MCP `2026-07-28`). It is nothing more than a collection of
  * per-method [[McpMethodHandler]]s (keyed by the wire method `String`) plus the conversion of a domain
  * [[McpError]] into the "special outer layer" ([[McpError.SpecialKind]]) the transport surfaces as
  * `401`/`403` — every other (protocol) error is folded into a successful JSON-RPC error body.
  *
  * Keyed by a plain method `String` so a consumer can register a handler for a method outside the built-in
  * surface. Deliberately transport-neutral and auth-free: **no** token validation or tool-visibility logic
  * lives here (that is the tool-provider's job); the dispatcher only threads an already-resolved principal
  * into each handler.
  */
final class McpServer(handlers: Map[String, McpMethodHandler[?, ?]], exposeInternalErrors: Boolean) {

  /** Dispatch a request into the response envelope; only auth ([[McpError.SpecialKind]]) errors escape. */
  def dispatch(request: API.request.RootServerRequest, principal: Option[McpPrincipal]): ZIO[Scope, McpError.SpecialKind, API.response.RootServerResponse] =
    McpServer.safe(request.id.getOrElse(API.RequestId.unknown), exposeInternalErrors) {
      handlers.get(request.method) match {
        case Some(handler) => handler.handle(request, principal)
        case None          => ZIO.fail { McpError.MethodNotFound(request.method) }
      }
    }

}
object McpServer {

  /**
    * Assemble the server from its config + an applied tool provider (wiring the supported method handlers).
    * The `provider` must have been `init`-ed in a [[zio.Scope]] that outlives the server (a provider may
    * register finalizers); the blessed path is [[layer]], which ties that scope to the app's lifetime.
    */
  def build(config: Config, provider: McpToolProvider.Applied): McpServer =
    McpServer(
      List[McpMethodHandler[?, ?]](
        ServerDiscoverHandler(config),
        ToolsListHandler(provider, config),
        ToolsCallHandler(provider, config),
      ).map { h => (h.method, h) }.toMap,
      config.exposeInternalErrors,
    )

  /**
    * Collapse a dispatch effect's `McpError` channel to only [[McpError.SpecialKind]] (auth errors the HTTP
    * layer surfaces as `401`/`403`): a [[McpError.ProtocolKind]] error becomes a **successful**
    * [[API.response.RootServerResponse]] — the JSON-RPC error body (HTTP `200`) echoing the request `id`.
    *
    * This is the single defect boundary: a defect is always logged server-side; whether its message is
    * *also* put on the wire (in the `InternalError` body) is gated by `exposeInternalErrors` (off by default
    * for the same reason oxygen-http gates it — don't leak internals to the model/client). Interruption is
    * re-raised, not masked into a success envelope.
    */
  def safe(id: API.RequestId, exposeInternalErrors: Boolean)(effect: ZIO[Scope, McpError, API.response.RootServerResponse]): ZIO[Scope, McpError.SpecialKind, API.response.RootServerResponse] =
    effect
      .catchAllCause { cause =>
        cause.failureOption match {
          case Some(mcpError)                  => ZIO.fail { mcpError }
          case None if cause.isInterruptedOnly => ZIO.refailCause { cause }
          case None                            =>
            val detail: Option[String] = Option.when(exposeInternalErrors) { cause.defects.headOption.fold("internal defect")(_.safeGetMessage) }
            ZIO.logErrorCause("MCP dispatch defect", cause) *> ZIO.fail { McpError.InternalError(detail) }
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
    * `server/discover`, the caching hints stamped on `discover`/`list` results, and whether an internal
    * defect's message is put on the wire (`exposeInternalErrors`, mirroring oxygen-http — off keeps the
    * `InternalError` body detail-free so nothing internal leaks to the model/client).
    */
  final case class Config(
      supportedVersions: List[API.ProtocolVersion],
      capabilities: API.response.ServerCapabilities,
      serverInfo: Option[API.Implementation],
      instructions: Option[String],
      discoverTtlMs: Long,
      listTtlMs: Long,
      cacheScope: API.response.CacheScope,
      exposeInternalErrors: Boolean,
  )

}
