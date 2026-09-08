package oxygen.mcp.domain

import oxygen.json.*
import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import oxygen.mcp.typeclass.McpRequestCodec
import oxygen.schema.JsonSchema
import zio.*

/**
  * The stateless MCP JSON-RPC dispatcher (MCP `2026-07-28`). Routes the three request methods the
  * server supports — `server/discover`, `tools/list`, `tools/call` — over a raw [[API.request.RootServerRequest]]
  * envelope, refining each into its typed request (via the per-method [[McpRequestCodec]]) and producing
  * either the method's result payload (as [[API.response.ServerResult]]) or a protocol [[McpError]].
  *
  * Deliberately transport-neutral and auth-free: **no** token validation lives here. The HTTP layer
  * ([[McpPrincipal]] resolution, the `401`/`403` OAuth gate, PRM) is `mcp-http`'s job; the dispatcher
  * only threads an already-resolved principal into each tool call. A tool's typed error (or an
  * argument-decode failure) is forced into a protocol [[McpError]] and flows out the error channel exactly
  * like the dispatcher's other protocol errors — so an auth error becomes a `401` at the HTTP boundary.
  */
final class McpServer(
    provider: McpToolProvider.Applied,
    val config: McpServer.Config,
) {

  /** Dispatch a request, yielding the method result payload or failing with a protocol [[McpError]]. */
  def dispatch(request: API.request.RootServerRequest, principal: Option[McpPrincipal]): ZIO[Scope, McpError, API.response.ServerResult] =
    request.method match {
      case API.McpMethod.ServerDiscover.method =>
        ZIO.succeed { API.response.ServerResult.wrap(encode(discoverResult)) }
      case API.McpMethod.ToolsList.method =>
        for {
          meta <- requireMeta(request)
          _ <- versionGateFail(meta)
          tools <- toolsListResult(principal)
        } yield API.response.ServerResult.wrap(encode(tools))
      case API.McpMethod.ToolsCall.method =>
        for {
          req <- ZIO.fromEither { summon[McpRequestCodec[ToolsCallRequest]].decode(request, principal) }
          _ <- versionGateFail(req._meta)
          res <- callTool(req)
        } yield API.response.ServerResult.wrap(encode(toCallResult(res)))
      case other =>
        ZIO.fail { McpError.MethodNotFound(other) }
    }

  private def callTool(req: ToolsCallRequest): ZIO[Scope, McpError, McpToolResult] =
    for {
      tool <- provider.getTool(req.params.name, req.principal)
      input = McpToolInput(
        arguments = req.params.arguments.getOrElse(API.request.ToolArguments.wrap(Json.obj())),
        meta = req._meta,
        principal = req.principal,
      )
      res <- tool.handle(input)
    } yield res

  private def requireMeta(request: API.request.RootServerRequest): IO[McpError, API.request.RequestMeta] =
    request._meta match
      case Some(meta) => ZIO.succeed { meta }
      case None       => ZIO.fail { McpError.InvalidRequest("Missing required `_meta` field") }

  private def versionGate(meta: API.request.RequestMeta): Option[McpError] =
    if config.supportedVersions.contains(meta.protocolVersion) then None
    else Some(McpError.UnsupportedProtocolVersion(meta.protocolVersion, config.supportedVersions))

  private def versionGateFail(meta: API.request.RequestMeta): IO[McpError, Unit] = versionGate(meta) match
    case Some(error) => ZIO.fail { error }
    case None        => ZIO.unit

  private def discoverResult: API.response.ServerDiscoverResponse =
    API.response.ServerDiscoverResponse(
      resultType = API.response.ResultType.Complete,
      supportedVersions = config.supportedVersions,
      capabilities = config.capabilities,
      instructions = config.instructions,
      serverInfo = config.serverInfo,
      ttlMs = config.discoverTtlMs,
      cacheScope = config.cacheScope,
    )

  private def toolsListResult(principal: Option[McpPrincipal]): IO[McpError, API.response.ListToolsResponse] =
    provider.listTools(principal).map { applied =>
      API.response.ListToolsResponse(
        resultType = API.response.ResultType.Complete,
        tools = applied.map(_.tool),
        nextCursor = None,
        ttlMs = config.listTtlMs,
        cacheScope = config.cacheScope,
      )
    }

  private def toCallResult(res: McpToolResult): API.response.CallToolResponse =
    API.response.CallToolResponse(
      resultType = API.response.ResultType.Complete,
      content = res.content,
      structuredContent = res.structuredContent,
      isError = Some(res.isError),
    )

  private def encode[A](a: A)(using schema: JsonSchema[A]): Json =
    schema.jsonEncoder.encodeJsonAST(a)

}
object McpServer {

  val appliedLayer: RLayer[McpToolProvider.Applied & McpServer.Config, McpServer] =
    ZLayer.fromFunction { McpServer.apply }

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
  )

}
