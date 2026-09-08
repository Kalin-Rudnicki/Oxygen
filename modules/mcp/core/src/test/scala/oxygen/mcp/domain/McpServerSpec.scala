package oxygen.mcp.domain

import oxygen.core.collection.Growable
import oxygen.json.*
import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import oxygen.predef.test.*
import oxygen.schema.JsonSchema
import zio.*

object McpServerSpec extends OxygenSpecDefault {

  // A tiny API + one manually-defined tool, applied to its impl and hosted as `AppliedMcpTools`.
  private trait Weather {
    def report(city: String): String
  }
  private object LiveWeather extends Weather {
    override def report(city: String): String = s"weather: $city"
  }

  private val reportTool: McpTool[Weather] =
    McpTool[Weather](
      tool = API.response.Tool(
        name = "get_weather",
        title = None,
        description = Some("Get the weather for a city."),
        inputSchema = API.response.ToolInputSchema.wrap(Json.obj("type" -> Json.string("object"))),
        outputSchema = None,
        annotations = None,
        icons = None,
      ),
      authType = ToolAuthType.NoAuth,
      handle = api =>
        input => {
          val city = input.arguments.value.collectFirst { case ("city", Json.Str(s)) => s }.getOrElse("?")
          ZIO.succeed(McpToolResult.text(api.report(city), isError = false))
        },
    )

  // A tool whose handler fails its (typed) `McpError` channel — an auth (special) error escapes as such.
  private val boomTool: McpTool[Weather] =
    McpTool[Weather](
      tool = API.response.Tool(
        name = "boom",
        title = None,
        description = None,
        inputSchema = API.response.ToolInputSchema.wrap(Json.obj("type" -> Json.string("object"))),
        outputSchema = None,
        annotations = None,
        icons = None,
      ),
      authType = ToolAuthType.NoAuth,
      handle = _ => _ => ZIO.fail(McpError.Forbidden("admin only")),
    )

  // A tool whose handler DIES (a defect, not a typed failure) — exercises the single defect boundary.
  private val explodeTool: McpTool[Weather] =
    McpTool[Weather](
      tool = API.response.Tool(
        name = "explode",
        title = None,
        description = None,
        inputSchema = API.response.ToolInputSchema.wrap(Json.obj("type" -> Json.string("object"))),
        outputSchema = None,
        annotations = None,
        icons = None,
      ),
      authType = ToolAuthType.NoAuth,
      handle = _ => _ => ZIO.die(new RuntimeException("boom-secret-internal-detail")),
    )

  private val cfg: McpServer.Config =
    McpServer.Config(
      supportedVersions = List(API.ProtocolVersion.V2026_07_28),
      capabilities = API.response.ServerCapabilities(None, None, None, None, None, Some(API.response.ServerCapabilities.Tools(None)), None),
      serverInfo = Some(API.Implementation("oxygen-mcp-test", None, "0.1.0", None, None, None)),
      instructions = None,
      discoverTtlMs = 0L,
      listTtlMs = 0L,
      cacheScope = API.response.CacheScope.Private,
      exposeInternalErrors = false,
    )

  // NOTE: the provider is `init`-ed into the *test's* Scope (not a scope closed before use) so a provider
  // that registers finalizers would live for the whole test — the correct lifetime, per `McpServer.layer`.
  private val serverZ: URIO[Scope, McpServer] = {
    val tools = AppliedMcpTools(Growable.many(List(reportTool.apply(LiveWeather), boomTool.apply(LiveWeather))))
    McpToolProvider.NoPreFilter.init(tools.arraySeq).orDie.map(McpServer.build(cfg, _))
  }

  /** A one-tool server hosting `explode`, built with `exposeInternalErrors` set as given. */
  private def explodeServer(exposeInternalErrors: Boolean): URIO[Scope, McpServer] = {
    val tools = AppliedMcpTools(Growable.single(explodeTool.apply(LiveWeather)))
    McpToolProvider.NoPreFilter.init(tools.arraySeq).orDie.map(McpServer.build(cfg.copy(exposeInternalErrors = exposeInternalErrors), _))
  }

  private def metaJson(version: String): String =
    s"""{ "io.modelcontextprotocol/protocolVersion": "$version", "io.modelcontextprotocol/clientCapabilities": {} }"""

  private def body(method: String, params: String): String =
    s"""{ "jsonrpc": "2.0", "id": 1, "method": "$method", "params": $params }"""

  /** Decode + dispatch a request body. `Left` is an escaped auth (special) error; `Right` is the response envelope. */
  private def dispatch(srv: McpServer, method: String, params: String): UIO[Either[McpError.SpecialKind, API.response.RootServerResponse]] = {
    val parsed: Either[McpError, API.request.RootServerRequest] =
      Json.parse(body(method, params)).leftMap(e => McpError.ParseError(e.toString)).flatMap(API.request.RootServerRequest.fromJson(_).leftMap(McpError.InvalidRequest(_)))
    ZIO.scoped {
      ZIO.fromEither(parsed).orDieWith(e => new RuntimeException(e.toString)).flatMap { req =>
        srv.dispatch(req, None).either
      }
    }
  }

  /** The success payload (a `SuccessResponse.result`), if the outcome was a success envelope. */
  private def payload(outcome: Either[McpError.SpecialKind, API.response.RootServerResponse]): Option[Json] =
    outcome match
      case Right(success: API.response.SuccessResponse) => Some(success.result.unwrap)
      case _                                            => None

  /** The JSON-RPC error, if the outcome was a (protocol) error envelope. */
  private def protocolError(outcome: Either[McpError.SpecialKind, API.response.RootServerResponse]): Option[API.response.JsonRpcError] =
    outcome match
      case Right(error: API.response.ErrorResponse) => Some(error.error)
      case _                                        => None

  private def decodeResult[A: JsonSchema](p: Json): Either[String, A] =
    JsonSchema[A].jsonCodec.decoder.decodeJsonString(p.showCompact).leftMap(_.toString)

  override def testSpec: TestSpec =
    suite("McpServerSpec")(
      test("server/discover advertises the supported version + server info") {
        for {
          srv <- serverZ
          outcome <- dispatch(srv, "server/discover", s"""{ "_meta": ${metaJson("2026-07-28")} }""")
        } yield assertTrue(
          payload(outcome).map(decodeResult[API.response.ServerDiscoverResponse]) == Some(
            Right(
              API.response.ServerDiscoverResponse(
                resultType = API.response.ResultType.Complete,
                supportedVersions = List(API.ProtocolVersion.V2026_07_28),
                capabilities = API.response.ServerCapabilities(None, None, None, None, None, Some(API.response.ServerCapabilities.Tools(None)), None),
                instructions = None,
                serverInfo = Some(API.Implementation("oxygen-mcp-test", None, "0.1.0", None, None, None)),
                ttlMs = 0L,
                cacheScope = API.response.CacheScope.Private,
              ),
            ),
          ),
        )
      },
      test("tools/list returns the registered tools") {
        for {
          srv <- serverZ
          outcome <- dispatch(srv, "tools/list", s"""{ "_meta": ${metaJson("2026-07-28")} }""")
        } yield assertTrue(
          payload(outcome).map(p => decodeResult[API.response.ListToolsResponse](p).map(_.tools.map(_.name).toList)) == Some(Right(List("get_weather", "boom"))),
        )
      },
      test("tools/call decodes, dispatches through the handler, and renders the result") {
        val params = s"""{ "name": "get_weather", "arguments": { "city": "Boston" }, "_meta": ${metaJson("2026-07-28")} }"""
        for {
          srv <- serverZ
          outcome <- dispatch(srv, "tools/call", params)
        } yield assertTrue(
          payload(outcome).map(decodeResult[API.response.CallToolResponse]) == Some(
            Right(API.response.CallToolResponse(
              resultType = API.response.ResultType.Complete,
              content = List(API.response.ContentBlock.Text("weather: Boston", None)),
              structuredContent = None,
              isError = Some(false),
            )),
          ),
        )
      },
      test("tools/call whose handler fails a special (auth) error escapes as that error") {
        val params = s"""{ "name": "boom", "arguments": {}, "_meta": ${metaJson("2026-07-28")} }"""
        for {
          srv <- serverZ
          outcome <- dispatch(srv, "tools/call", params)
        } yield assertTrue(outcome == Left(McpError.Forbidden("admin only")))
      },
      test("a tool defect renders a detail-free InternalError when exposeInternalErrors is off (no leak to the model)") {
        val params = s"""{ "name": "explode", "arguments": {}, "_meta": ${metaJson("2026-07-28")} }"""
        for {
          srv <- explodeServer(exposeInternalErrors = false)
          outcome <- dispatch(srv, "tools/call", params)
        } yield assertTrue(
          protocolError(outcome).exists(e => e.code == RpcErrorCode.InternalError.code && e.message == "internal error" && !e.message.contains("boom-secret")),
        )
      },
      test("a tool defect includes the defect message when exposeInternalErrors is on") {
        val params = s"""{ "name": "explode", "arguments": {}, "_meta": ${metaJson("2026-07-28")} }"""
        for {
          srv <- explodeServer(exposeInternalErrors = true)
          outcome <- dispatch(srv, "tools/call", params)
        } yield assertTrue(
          protocolError(outcome).exists(e => e.code == RpcErrorCode.InternalError.code && e.message.contains("boom-secret-internal-detail")),
        )
      },
      test("an unknown method renders a MethodNotFound protocol error body") {
        for {
          srv <- serverZ
          outcome <- dispatch(srv, "resources/list", s"""{ "_meta": ${metaJson("2026-07-28")} }""")
        } yield assertTrue(
          protocolError(outcome).exists(e => e.code == RpcErrorCode.MethodNotFound.code && e.message.contains("resources/list")),
        )
      },
      test("tools/call for an unknown tool renders an InvalidTool protocol error body") {
        val params = s"""{ "name": "does_not_exist", "arguments": {}, "_meta": ${metaJson("2026-07-28")} }"""
        for {
          srv <- serverZ
          outcome <- dispatch(srv, "tools/call", params)
        } yield assertTrue(
          protocolError(outcome).exists(e => e.code == RpcErrorCode.InvalidParams.code && e.message.contains("invalid tool 'does_not_exist'")),
        )
      },
      test("an unsupported protocol version renders an error body") {
        for {
          srv <- serverZ
          outcome <- dispatch(srv, "tools/list", s"""{ "_meta": ${metaJson("1999-01-01")} }""")
        } yield assertTrue(protocolError(outcome).exists(_.code == RpcErrorCode.UnsupportedProtocolVersion.code))
      },
      test("McpPrincipal.decodeOption: case-insensitive scheme, rejects a missing/empty/whitespace token") {
        assertTrue(
          McpPrincipal.decodeOption("Bearer abc").map(_.unwrap) == Some("abc"),
          McpPrincipal.decodeOption("bearer abc").map(_.unwrap) == Some("abc"), // scheme is case-insensitive
          McpPrincipal.decodeOption("Bearer ") == None, // empty token is NOT a principal
          McpPrincipal.decodeOption("Bearer   ") == None, // whitespace-only token is NOT a principal
          McpPrincipal.decodeOption("Bearer \t") == None, // ...including a tab
          McpPrincipal.decodeOption("Bearer a b") == None, // an internal-whitespace token is rejected
          McpPrincipal.decodeOption("Bearer") == None, // no scheme separator
          McpPrincipal.decodeOption("Basic abc") == None, // wrong scheme
          McpPrincipal.decodeOption("") == None,
        )
      },
      test("a JSON-RPC error renders with the request id and error code") {
        val id = API.RequestId.wrap(Json.number(1))
        val rendered = McpCodec.renderResponse(id, McpError.InvalidTool("x"))
        val expected =
          API.response.ErrorResponse(API.JsonRpcVersion.V2, id, API.response.JsonRpcError(RpcErrorCode.InvalidParams.code, "invalid tool 'x'", None))
        assertTrue(rendered == expected)
      },
    )

}
