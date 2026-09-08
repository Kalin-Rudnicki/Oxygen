package oxygen.example.webServer.mcp

import oxygen.json.*
import oxygen.mcp.api.model.*
import oxygen.mcp.api.model.request.RootServerRequest
import oxygen.mcp.api.model.response.*
import oxygen.mcp.domain.*
import oxygen.mcp.domain.model.*
import oxygen.predef.test.*
import oxygen.schema.JsonSchema
import zio.*

/**
  * End-to-end check of the example `NoteApi` as MCP tools, using the new decoupled stack: the same
  * trait's tools are derived via `DeriveMcp` (`McpTools.empty.add[NoteApi]`) and materialized by
  * providing the `Ref`-backed in-memory impl to `.toLayer`; a `create` -> `get` round-trip goes
  * through that impl (no DB), dispatched by `McpServer`.
  *
  * `oxygen-mcp-core` is a test-only dependency of the example, so rather than `NoteApi derives DeriveMcp`
  * on the (main-source) trait, the `DeriveMcp[NoteApi]` instance is summoned here in test scope.
  */
object NoteMcpSpec extends OxygenSpecDefault {

  // By default a derived tool's typed error `E` becomes an `isError` result (see `McpToolResponseSchema.Failure`);
  // this consumer overrides that to map its domain error onto a protocol `McpError` instead — here a
  // `NoteError.NotFound` -> `McpError.InvalidParams` naming the offending `id`.
  private given McpToolResponseSchema.Failure[NoteError] = e =>
    e match {
      case NoteError.NotFound(id) => McpError.InvalidParams("id", s"note not found: $id")
    }

  private given DeriveMcp[NoteApi] = DeriveMcp.derived[NoteApi]

  private val meta: String = """{ "io.modelcontextprotocol/protocolVersion": "2026-07-28", "io.modelcontextprotocol/clientCapabilities": {} }"""

  private val config: McpServer.Config =
    McpServer.Config(
      supportedVersions = List(ProtocolVersion.V2026_07_28),
      capabilities = ServerCapabilities(None, None, None, None, None, Some(ServerCapabilities.Tools(None)), None),
      serverInfo = Some(Implementation("oxygen-example", None, "test", None, None, None)),
      instructions = None,
      discoverTtlMs = 0L,
      listTtlMs = 0L,
      cacheScope = CacheScope.Private,
      exposeInternalErrors = false,
    )

  // Built into the test's Scope (not one closed before use) so the provider's lifetime is correct.
  private def newServer: URIO[Scope, McpServer] =
    McpTools.empty
      .add[NoteApi]
      .toLayer
      .build
      .flatMap(env => McpToolProvider.NoPreFilter.init(env.get[AppliedMcpTools].arraySeq))
      .map(McpServer.build(config, _))
      .provideSomeLayer[Scope](NoteApiImpl.layer)
      .orDie

  /** Dispatch a request body. `Left` is an escaped auth (special) error; `Right` is the response envelope. */
  private def dispatch(server: McpServer, method: String, params: String): UIO[Either[McpError.SpecialKind, RootServerResponse]] = {
    val bodyStr = s"""{ "jsonrpc": "2.0", "id": 1, "method": "$method", "params": $params }"""
    val parsed: Either[McpError, RootServerRequest] =
      Json.parse(bodyStr).leftMap(e => McpError.ParseError(e.toString)).flatMap(RootServerRequest.fromJson(_).leftMap(McpError.InvalidRequest(_)))
    ZIO.scoped {
      ZIO.fromEither(parsed).orDieWith(e => new RuntimeException(e.toString)).flatMap { req =>
        server.dispatch(req, None).either
      }
    }
  }

  /** The success payload, or throw on any non-success outcome. */
  private def payload(outcome: Either[McpError.SpecialKind, RootServerResponse]): Json =
    outcome match
      case Right(success: SuccessResponse) => success.result.unwrap
      case other                           => throw new AssertionError(s"not a success result: $other")

  private def listTools(server: McpServer): UIO[List[Tool]] =
    dispatch(server, "tools/list", s"""{ "_meta": $meta }""").map { outcome =>
      JsonSchema[ListToolsResponse].jsonCodec.decoder.decodeJsonString(payload(outcome).showCompact).map(_.tools.toList).getOrElse(Nil)
    }

  private def callResult(server: McpServer, name: String, args: String): UIO[CallToolResponse] =
    dispatch(server, "tools/call", s"""{ "name": "$name", "arguments": $args, "_meta": $meta }""").map { outcome =>
      JsonSchema[CallToolResponse].jsonCodec.decoder.decodeJsonString(payload(outcome).showCompact).getOrElse(throw new AssertionError("could not decode CallToolResponse"))
    }

  private def strField(json: Json, name: String): Option[String] =
    json match {
      case Json.Obj(fields) => fields.collectFirst { case (`name`, Json.Str(s)) => s }
      case _                => None
    }

  override def testSpec: TestSpec =
    suite("NoteMcpSpec")(
      test("NoteApi derives its three abstract methods as MCP tools") {
        for {
          srv <- newServer
          tools <- listTools(srv)
        } yield assertTrue(tools.map(_.name).toSet == Set("create", "get", "list"))
      },
      test("create then get round-trips through the Ref-backed in-memory store") {
        for {
          srv <- newServer
          created <- callResult(srv, "create", """{ "req": { "title": "Hello", "body": "World" } }""")
          note = created.structuredContent.getOrElse(Json.Null)
          id = strField(note, "id").getOrElse("")
          got <- callResult(srv, "get", s"""{ "id": ${Json.string(id).showCompact} }""")
          gotNote = got.structuredContent.getOrElse(Json.Null)
        } yield assertTrue(
          created.isError == Some(false),
          strField(note, "title").contains("Hello"),
          id.startsWith("note-"),
          strField(gotNote, "id").contains(id),
          strField(gotNote, "body").contains("World"),
        )
      },
      test("get on a missing id renders a protocol McpError body via the custom Failure") {
        for {
          srv <- newServer
          got <- dispatch(srv, "tools/call", s"""{ "name": "get", "arguments": { "id": "nope" }, "_meta": $meta }""")
        } yield assertTrue(
          got match {
            case Right(error: ErrorResponse) => error.error.code == RpcErrorCode.InvalidParams.code && error.error.message.contains("nope")
            case _                           => false
          },
        )
      },
      test("a model field's @doc flows into the derived tool's input schema") {
        for {
          srv <- newServer
          tools <- listTools(srv)
          create = tools.find(_.name == "create").getOrElse(throw new AssertionError("no create tool"))
        } yield assertTrue(create.inputSchema.toString.contains("Short, human-readable title."))
      },
    )

}
