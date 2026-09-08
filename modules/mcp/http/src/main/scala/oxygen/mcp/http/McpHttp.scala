package oxygen.mcp.http

import oxygen.http.server.*
import oxygen.json.Json
import oxygen.mcp.api.model.RequestId
import oxygen.mcp.api.model as API
import oxygen.mcp.domain.*
import oxygen.mcp.domain.model.*
import oxygen.predef.core.*
import zio.*
import zio.http.{Body, Header, MediaType, Method, Response, Status}

/**
  * The Streamable-HTTP transport for an MCP [[McpServer]] (MCP `2026-07-28`), built as hand-rolled
  * **oxygen-http** endpoints (routes in the endpoint tree) via [[HttpRoute]]. Mount the returned
  * [[AppliedEndpoint]]s alongside any other oxygen-http endpoints:
  *
  *   - `POST /mcp` — the JSON-RPC endpoint (single JSON response per call; no SSE). Decodes the raw
  *     [[API.request.RootServerRequest]] envelope, resolves the caller (via [[McpTokenVerifier]]),
  *     dispatches, and renders. A protocol error is HTTP `200` with a JSON-RPC error body; auth failures
  *     are a real HTTP `401`/`403` with a `WWW-Authenticate` challenge.
  *   - `GET /.well-known/oauth-protected-resource` (+ the path-suffixed variant) — RFC 9728 PRM, only
  *     when a [[ProtectedResourceMetadata]] is configured.
  *
  * Per-tool auth enforcement (a tool that requires auth called without a resolved principal) lives in the
  * [[McpToolProvider]] and surfaces as an [[McpError.Unauthorized]] → `401` here.
  */
final case class McpHttp(
    server: McpServer,
    auth: McpHttp.Auth,
    config: McpHttp.Config,
) {

  private val resourceMetadataUrl: String = "/" + config.resourceMetadataPath.mkString("/")
  private val resourceMetadataPathSuffixed: List[String] = config.resourceMetadataPath ++ config.mcpPath

  /** The MCP HTTP surface as oxygen-http endpoints, ready to mount on a server. */
  def endpoints: Growable[AppliedEndpoint] =
    Growable.single(mcpEndpoint) ++
      Growable.many(auth.protectedResourceMetadata.toList.flatMap(prmEndpoints))

  private def mcpEndpoint: AppliedEndpoint =
    HttpRoute(
      apiName = "mcp".some,
      endpointName = "rpc",
      method = Method.POST,
      path = config.mcpPath,
      doc = "MCP Streamable-HTTP JSON-RPC endpoint.".some,
    ) { input =>
      input.request.body.asString.orDie.flatMap { body =>
        handleRpc(body, input.request.headers.rawHeader("Authorization"))
      }
    }

  private def prmEndpoints(prm: ProtectedResourceMetadata): List[AppliedEndpoint] = {
    def prmEndpoint(name: String, path: List[String]): AppliedEndpoint =
      HttpRoute(
        apiName = "mcp".some,
        endpointName = name,
        method = Method.GET,
        path = path,
        doc = "RFC 9728 Protected Resource Metadata.".some,
      )(_ => ZIO.succeed(jsonResponse(prm.toJson)))

    List(
      prmEndpoint("protectedResourceMetadata", config.resourceMetadataPath),
      prmEndpoint("protectedResourceMetadataSuffixed", resourceMetadataPathSuffixed),
    )
  }

  /**
    * Extract the raw bearer token from an `Authorization` header value: strip the `Bearer ` scheme
    * (case-insensitive) if present, trim, and drop an empty result — so a [[McpTokenVerifier]] always
    * receives the stripped, non-empty token its contract promises (a blank/`"Bearer "` header → `None`).
    */
  private def bearerToken(header: Option[String]): Option[String] =
    header.map(_.trim).flatMap { raw =>
      val token = if raw.regionMatches(true, 0, "Bearer ", 0, 7) then raw.substring(7).trim else raw
      Option.when(token.nonEmpty)(token)
    }

  extension (self: Json)
    private def bestEffortId: RequestId =
      RequestId.wrap {
        (for {
          obj <- self match { case obj: Json.Obj => obj.some; case _ => None }
          id <- obj.value.collectFirst { case ("id", id) => id }
        } yield id).getOrElse(Json.Null)
      }

  private def handleRpc(bodyStr: String, rawAuthHeader: Option[String]): URIO[Scope, Response] = {
    val (reqId, decoded): (RequestId, Either[McpError, API.request.RootServerRequest]) =
      Json.parse(bodyStr) match
        case Left(err)   => (RequestId.unknown, McpError.ParseError(err.getMessage).asLeft)
        case Right(json) => (json.bestEffortId, API.request.RootServerRequest.fromJson(json))

    // `server.dispatch` already renders protocol errors into the envelope; only decode / auth (SpecialKind)
    // errors escape here — a decode failure renders as a JSON-RPC error body, an auth failure as 401/403.
    val effect: ZIO[Scope, McpError, API.response.RootServerResponse] =
      for {
        req <- ZIO.fromEither { decoded }
        principal <- resolvePrincipal(bearerToken(rawAuthHeader))
        resp <- server.dispatch(req, principal)
      } yield resp

    effect.foldCauseZIO(
      cause =>
        cause.failureOption match {
          case Some(err) => ZIO.succeed { renderMcpError(reqId, err) }
          case None      => ZIO.succeed { renderMcpError(reqId, McpError.InternalError(Some(cause.prettyPrint))) }
        },
      resp => ZIO.succeed { jsonResponse(McpCodec.encodeResponse(resp)) },
    )
  }

  /**
    * Resolve the caller from a presented bearer: validate it through the configured [[McpTokenVerifier]]
    * (a failure is an [[McpError.Unauthorized]] → `401`). No bearer, or no verifier configured, → no
    * principal (`None`); the [[McpToolProvider]] then decides whether the target tool tolerates that.
    */
  private def resolvePrincipal(bearer: Option[String]): ZIO[Scope, McpError, Option[McpPrincipal]] =
    (bearer, auth.verifier) match
      case (Some(raw), Some(verifier)) => verifier.verify(raw).mapBoth(McpError.Unauthorized(_), _.some)
      case _                           => ZIO.none

  private def jsonResponse(json: Json): Response =
    Response(status = Status.Ok, body = Body.fromCharSequence(json.showCompact))
      .addHeader(Header.ContentType(MediaType.application.json))

  private def bearerChallenge(error: String): String =
    if auth.protectedResourceMetadata.isDefined then s"""Bearer resource_metadata="$resourceMetadataUrl", error="$error""""
    else s"""Bearer error="$error""""

  private def renderMcpError(id: RequestId, err: McpError): Response =
    err.kind match {
      case McpError.Kind.Protocol =>
        jsonResponse(McpCodec.encodeResponse(McpCodec.renderResponse(id, err)))
      case McpError.Kind.Unauthorized =>
        Response(status = Status.Unauthorized, body = Body.fromCharSequence(err.message))
          .addHeader(Header.ContentType(MediaType.text.plain))
          .addHeader("WWW-Authenticate", bearerChallenge("invalid_token"))
      case McpError.Kind.Forbidden =>
        Response(status = Status.Forbidden, body = Body.fromCharSequence(err.message))
          .addHeader(Header.ContentType(MediaType.text.plain))
          .addHeader("WWW-Authenticate", bearerChallenge("insufficient_scope"))
    }

}
object McpHttp {

  final case class Config(mcpPath: List[String], resourceMetadataPath: List[String])
  object Config {
    val default: Config = Config(List("mcp"), List(".well-known", "oauth-protected-resource"))
  }

  /**
    * The server's authentication wiring: the token [[McpTokenVerifier]] (absent = unauthenticated), the
    * per-tool [[ScopePolicy]], and the optional RFC 9728 [[ProtectedResourceMetadata]] published for
    * client discovery.
    */
  final case class Auth(
      verifier: Option[McpTokenVerifier],
      scopePolicy: ScopePolicy,
      protectedResourceMetadata: Option[ProtectedResourceMetadata],
  )
  object Auth {

    /** The zero-config default: no verifier, no scopes, no PRM — an unauthenticated server. */
    val unauthenticated: Auth = Auth(None, ScopePolicy.none, None)

    def apply(verifier: McpTokenVerifier, scopePolicy: ScopePolicy, prm: ProtectedResourceMetadata): Auth =
      Auth(verifier.some, scopePolicy, prm.some)

    /** A bearer-authenticated server (no scope policy) publishing the given PRM. */
    def bearer(verifier: McpTokenVerifier, prm: ProtectedResourceMetadata): Auth =
      Auth(verifier.some, ScopePolicy.none, prm.some)

  }

  /** An unauthenticated MCP server's endpoints on the default paths. */
  def endpoints(server: McpServer): Growable[AppliedEndpoint] =
    McpHttp(server, Auth.unauthenticated, Config.default).endpoints

  def endpoints(server: McpServer, auth: Auth): Growable[AppliedEndpoint] =
    McpHttp(server, auth, Config.default).endpoints

  def endpoints(server: McpServer, auth: Auth, config: Config): Growable[AppliedEndpoint] =
    McpHttp(server, auth, config).endpoints

}
