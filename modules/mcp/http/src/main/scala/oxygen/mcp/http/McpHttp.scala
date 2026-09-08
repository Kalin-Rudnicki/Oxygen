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
  *     [[API.request.RootServerRequest]] envelope, threads the bearer through as the [[McpPrincipal]],
  *     dispatches, and renders. A protocol error is HTTP `200` with a JSON-RPC error body; an auth error
  *     is a real HTTP `401`/`403` with a `WWW-Authenticate` challenge.
  *   - `GET /.well-known/oauth-protected-resource` (+ the path-suffixed variant) — RFC 9728 PRM, only
  *     when a [[ProtectedResourceMetadata]] is configured.
  *
  * **The transport does no token validation** — the bearer is passed straight through as the principal.
  * All auth (whether a token must be present, tool visibility, and any real validation) lives in the
  * [[McpToolProvider]]: the built-ins gate on presence, and a consumer supplies a custom provider for more.
  */
final case class McpHttp(
    server: McpServer,
    config: McpHttp.Config,
) {

  private val resourceMetadataUrl: String = "/" + config.resourceMetadataPath.mkString("/")
  private val resourceMetadataPathSuffixed: List[String] = config.resourceMetadataPath ++ config.mcpPath

  /** The MCP HTTP surface as oxygen-http endpoints, ready to mount on a server. */
  def endpoints: Growable[AppliedEndpoint] =
    Growable.single(mcpEndpoint) ++
      Growable.many(config.protectedResourceMetadata.toList.flatMap(prmEndpoints))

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

  extension (self: Json)
    private def bestEffortId: RequestId =
      RequestId.wrap {
        (for {
          obj <- self match { case obj: Json.Obj => obj.some; case _ => None }
          id <- obj.valueMap.get("id")
        } yield id).getOrElse(Json.Null)
      }

  private def handleRpc(bodyStr: String, rawAuthHeader: Option[String]): URIO[Scope, Response] = {
    // A JSON syntax failure is a `ParseError` (-32700); a valid-json-but-wrong-shape envelope is a
    // structural `InvalidRequest` (-32600) — `fromJson` reports the latter as a plain message.
    val (reqId, decoded): (RequestId, Either[McpError, API.request.RootServerRequest]) =
      Json.parse(bodyStr) match
        case Left(err)   => (RequestId.unknown, McpError.ParseError(err.getMessage).asLeft)
        case Right(json) => (json.bestEffortId, API.request.RootServerRequest.fromJson(json).leftMap(McpError.InvalidRequest(_)))

    // The bearer, if present, IS the principal — no validation here (that is the provider's job).
    val principal: Option[McpPrincipal] = rawAuthHeader.flatMap(McpPrincipal.decodeOption)

    decoded match {
      // A JSON-RPC 2.0 notification (a request with no `id`) MUST NOT be answered — accept it with an empty
      // 202 rather than emitting an `id: null` error body.
      case Right(req) if req.id.isEmpty =>
        ZIO.succeed { Response(status = Status.Accepted) }
      case _ =>
        // `server.dispatch` already renders protocol errors into the envelope; only a decode error or an
        // auth (SpecialKind) error is left in the error channel — a decode failure renders as a JSON-RPC
        // error body, auth as 401/403. A genuine defect (there should be none here) escapes as a 500.
        val effect: ZIO[Scope, McpError, API.response.RootServerResponse] =
          ZIO.fromEither { decoded }.flatMap { req => server.dispatch(req, principal) }

        effect.foldZIO(
          err => ZIO.succeed { renderMcpError(reqId, err) },
          resp => ZIO.succeed { jsonResponse(McpCodec.encodeResponse(resp)) },
        )
    }
  }

  private def jsonResponse(json: Json): Response =
    Response(status = Status.Ok, body = Body.fromCharSequence(json.showCompact))
      .addHeader(Header.ContentType(MediaType.application.json))

  // Core never validates a token, so the challenge carries no `error` code (RFC 6750 §3.1) — only the
  // optional RFC 9728 `resource_metadata` pointer when a PRM document is configured.
  private def bearerChallenge: String =
    config.protectedResourceMetadata match {
      case Some(_) => s"""Bearer resource_metadata="$resourceMetadataUrl""""
      case None    => "Bearer"
    }

  private def challengeResponse(status: Status, message: String, challenge: String): Response =
    Response(status = status, body = Body.fromCharSequence(message))
      .addHeader(Header.ContentType(MediaType.text.plain))
      .addHeader("WWW-Authenticate", challenge)

  private def renderMcpError(id: RequestId, err: McpError): Response =
    err match {
      case protocol: McpError.ProtocolKind => jsonResponse(McpCodec.encodeResponse(McpCodec.renderResponse(id, protocol)))
      // Core does no token validation, so a 401 means "no acceptable credentials were sent" — per RFC 6750
      // §3.1 the challenge omits an `error` code (it is not `invalid_token`; the client should authenticate).
      case _: McpError.UnauthorizedKind => challengeResponse(Status.Unauthorized, err.message, bearerChallenge)
      case _: McpError.ForbiddenKind    => challengeResponse(Status.Forbidden, err.message, bearerChallenge)
    }

}
object McpHttp {

  /**
    * HTTP surface configuration: the `POST /mcp` path, the RFC 9728 metadata path, and the optional
    * [[ProtectedResourceMetadata]] to publish there (OAuth discovery only — not enforcement).
    */
  final case class Config(
      mcpPath: List[String],
      resourceMetadataPath: List[String],
      protectedResourceMetadata: Option[ProtectedResourceMetadata],
  )
  object Config {
    val default: Config = Config(List("mcp"), List(".well-known", "oauth-protected-resource"), None)
    def apply(prm: ProtectedResourceMetadata): Config = default.copy(protectedResourceMetadata = prm.some)
  }

  def endpoints(server: McpServer): Growable[AppliedEndpoint] =
    McpHttp(server, Config.default).endpoints

  def endpoints(server: McpServer, config: Config): Growable[AppliedEndpoint] =
    McpHttp(server, config).endpoints

}
