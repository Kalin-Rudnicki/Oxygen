package oxygen.mcp.http

import oxygen.core.collection.Growable
import oxygen.http.model.internal.ReceivedRequest
import oxygen.http.server.*
import oxygen.json.*
import oxygen.mcp.api.model.*
import oxygen.mcp.api.model.response.*
import oxygen.mcp.domain.*
import oxygen.mcp.domain.model.*
import oxygen.predef.test.*
import oxygen.schema.JsonSchema
import zio.*
import zio.http.*

object McpHttpSpec extends OxygenSpecDefault {

  private trait Api { def echo(msg: String): String }
  private object LiveApi extends Api { override def echo(msg: String): String = msg }

  private def tool(name: String, requiresAuth: Boolean): McpTool[Api] =
    McpTool[Api](
      tool = Tool(name, None, Some("echo"), ToolInputSchema.wrap(Json.obj("type" -> Json.string("object"))), None, None, None),
      authType = if requiresAuth then ToolAuthType.RequiredAuth else ToolAuthType.NoAuth,
      handle = api => _ => ZIO.succeed(McpToolResult.text(api.echo(name), isError = false)),
    )

  private val config: McpServer.Config =
    McpServer.Config(
      supportedVersions = List(ProtocolVersion.V2026_07_28),
      capabilities = ServerCapabilities(None, None, None, None, None, Some(ServerCapabilities.Tools(None)), None),
      serverInfo = Some(Implementation("oxygen-mcp-http-test", None, "0.1.0", None, None, None)),
      instructions = None,
      discoverTtlMs = 0L,
      listTtlMs = 0L,
      cacheScope = CacheScope.Private,
      exposeInternalErrors = false,
    )

  // `FilterRequiredAuth`: auth-required tools are hidden from an unauthenticated `tools/list` and gated on
  // `tools/call` (a missing principal -> Unauthorized -> 401). The HTTP layer does no token validation — a
  // present bearer is simply threaded through as the principal.
  // The provider is `init`-ed into the test's Scope (not one closed before use) — the correct lifetime.
  private val serverZ: URIO[Scope, McpServer] = {
    val tools = AppliedMcpTools(Growable.many(List(tool("open", requiresAuth = false), tool("secure", requiresAuth = true)).map(_.apply(LiveApi))))
    McpToolProvider.FilterRequiredAuth.init(tools.arraySeq).orDie.map(McpServer.build(config, _))
  }

  private def mcpEndpoint(srv: McpServer): AppliedEndpoint =
    McpHttp.endpoints(srv).toArraySeq.find(e => e.method.contains(Method.POST)).get

  /** Drive a request straight through the endpoint's `handle` (as the endpoint tree would). */
  private def postTo(endpoint: AppliedEndpoint, bearer: Option[String], body: String): UIO[Response] =
    ZIO.scoped {
      for {
        base <- ZIO.succeed(Request(method = Method.POST, url = URL.root / "mcp", body = Body.fromString(body)))
        request <- ReceivedRequest.fromRequest(bearer.fold(base)(b => base.addHeader("Authorization", s"Bearer $b")))
        input = EndpointInput(request, ServerErrorConfig(exposeInternalErrors = false))
        maybe <- endpoint.handle(input).getOrElse(ZIO.none)
      } yield maybe.get
    }

  private val meta: String = """{ "io.modelcontextprotocol/protocolVersion": "2026-07-28", "io.modelcontextprotocol/clientCapabilities": {} }"""

  /** Decode a `tools/call` response body into its typed `CallToolResponse` (or the reason it isn't one). */
  private def callResult(str: String): Either[String, CallToolResponse] =
    for {
      json <- Json.parse(str).leftMap(_.toString)
      resp <- JsonSchema[RootServerResponse].jsonDecoder.decodeJsonAST(json).leftMap(_.toString)
      result <- resp match {
        case s: SuccessResponse => Right(s.result.unwrap)
        case e: ErrorResponse   => Left(s"error response: ${e.error.message}")
      }
      call <- JsonSchema[CallToolResponse].jsonDecoder.decodeJsonAST(result).leftMap(_.toString)
    } yield call

  /** The JSON-RPC error code from an error-response body (or the reason it wasn't one). */
  private def errorCode(str: String): Either[String, Int] =
    for {
      json <- Json.parse(str).leftMap(_.toString)
      resp <- JsonSchema[RootServerResponse].jsonDecoder.decodeJsonAST(json).leftMap(_.toString)
      code <- resp match {
        case e: ErrorResponse   => Right(e.error.code)
        case _: SuccessResponse => Left("expected an error response, got a success")
      }
    } yield code

  override def testSpec: TestSpec =
    suite("McpHttpSpec")(
      test("POST /mcp tools/list returns 200; an unauthenticated caller sees only the non-auth tools") {
        val body = s"""{ "jsonrpc": "2.0", "id": 1, "method": "tools/list", "params": { "_meta": $meta } }"""
        for {
          srv <- serverZ
          resp <- postTo(mcpEndpoint(srv), None, body)
          str <- resp.body.asString
        } yield assertTrue(resp.status == Status.Ok, str.contains("\"open\""), !str.contains("\"secure\""))
      },
      test("POST /mcp tools/call on an auth-required tool with no bearer is a real 401 (no error code — core never validates)") {
        val body = s"""{ "jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": { "name": "secure", "arguments": {}, "_meta": $meta } }"""
        for {
          srv <- serverZ
          resp <- postTo(mcpEndpoint(srv), None, body)
        } yield assertTrue(
          resp.status == Status.Unauthorized,
          // No PRM configured + no validation, so the challenge is exactly `Bearer` (no `error=`/`resource_metadata=`).
          resp.headers.rawHeader("WWW-Authenticate") == Some("Bearer"),
        )
      },
      test("POST /mcp tools/call on an auth-required tool with an empty/whitespace bearer is still a 401") {
        val body = s"""{ "jsonrpc": "2.0", "id": 2, "method": "tools/call", "params": { "name": "secure", "arguments": {}, "_meta": $meta } }"""
        // `postTo` sends `Authorization: Bearer <b>`; "" -> "Bearer ", " " -> "Bearer  ", "\t" -> "Bearer \t".
        def statusFor(b: String): URIO[Scope, Status] = serverZ.flatMap(srv => postTo(mcpEndpoint(srv), Some(b), body)).map(_.status)
        for {
          empty <- statusFor("")
          spaces <- statusFor("   ")
          tab <- statusFor("\t")
        } yield assertTrue(empty == Status.Unauthorized, spaces == Status.Unauthorized, tab == Status.Unauthorized)
      },
      test("POST /mcp tools/call on an auth-required tool with a bearer present succeeds (no validation in core)") {
        val body = s"""{ "jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": { "name": "secure", "arguments": {}, "_meta": $meta } }"""
        for {
          srv <- serverZ
          resp <- postTo(mcpEndpoint(srv), Some("any-token"), body)
          str <- resp.body.asString
        } yield assertTrue(
          resp.status == Status.Ok,
          callResult(str) == Right(
            CallToolResponse(ResultType.Complete, List(ContentBlock.Text("secure", None)), None, Some(false)),
          ),
        )
      },
      test("POST /mcp tools/call on an open tool returns 200 and the result") {
        val body = s"""{ "jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": { "name": "open", "arguments": {}, "_meta": $meta } }"""
        for {
          srv <- serverZ
          resp <- postTo(mcpEndpoint(srv), None, body)
          str <- resp.body.asString
        } yield assertTrue(resp.status == Status.Ok, str.contains("open"), str.contains("\"result\""))
      },
      test("POST /mcp with malformed JSON is a 200 JSON-RPC ParseError (-32700)") {
        for {
          srv <- serverZ
          resp <- postTo(mcpEndpoint(srv), None, "{ not json ")
          str <- resp.body.asString
        } yield assertTrue(resp.status == Status.Ok, errorCode(str) == Right(RpcErrorCode.ParseError.code))
      },
      test("POST /mcp with a structurally-invalid envelope (no `method`) is a 200 InvalidRequest (-32600)") {
        val body = s"""{ "jsonrpc": "2.0", "id": 5, "params": { "_meta": $meta } }"""
        for {
          srv <- serverZ
          resp <- postTo(mcpEndpoint(srv), None, body)
          str <- resp.body.asString
        } yield assertTrue(resp.status == Status.Ok, errorCode(str) == Right(RpcErrorCode.InvalidRequest.code))
      },
      test("POST /mcp with an unknown method is a 200 MethodNotFound (-32601)") {
        val body = s"""{ "jsonrpc": "2.0", "id": 6, "method": "resources/list", "params": { "_meta": $meta } }"""
        for {
          srv <- serverZ
          resp <- postTo(mcpEndpoint(srv), None, body)
          str <- resp.body.asString
        } yield assertTrue(resp.status == Status.Ok, errorCode(str) == Right(RpcErrorCode.MethodNotFound.code))
      },
      test("POST /mcp with an unsupported protocol version is a 200 UnsupportedProtocolVersion (-32022)") {
        val badMeta = """{ "io.modelcontextprotocol/protocolVersion": "1999-01-01", "io.modelcontextprotocol/clientCapabilities": {} }"""
        val body = s"""{ "jsonrpc": "2.0", "id": 7, "method": "tools/list", "params": { "_meta": $badMeta } }"""
        for {
          srv <- serverZ
          resp <- postTo(mcpEndpoint(srv), None, body)
          str <- resp.body.asString
        } yield assertTrue(resp.status == Status.Ok, errorCode(str) == Right(RpcErrorCode.UnsupportedProtocolVersion.code))
      },
      test("POST /mcp of a notification (no `id`) is a 202 with no body — never an `id: null` reply") {
        val body = s"""{ "jsonrpc": "2.0", "method": "tools/list", "params": { "_meta": $meta } }"""
        for {
          srv <- serverZ
          resp <- postTo(mcpEndpoint(srv), None, body)
          str <- resp.body.asString
        } yield assertTrue(resp.status == Status.Accepted, str.isEmpty)
      },
    )

}
