package oxygen.mcp.generic

import oxygen.json.*
import oxygen.mcp.api.model as API
import oxygen.mcp.domain.*
import oxygen.mcp.domain.model.*
import oxygen.mcp.typeclass.*
import oxygen.predef.test.*
import oxygen.schema.{JsonSchema, PlainTextSchema}
import zio.*

object McpDeriveSpec extends OxygenSpecDefault {

  // A trait whose abstract methods become MCP tools by derivation.
  private trait Calculator derives DeriveMcp {
    @mcpDoc("adds two integers") def add(a: Int, b: Int): URIO[Scope, Int]
    def greet(@mcpDoc("who to greet") name: String): URIO[Scope, String]
  }
  private object LiveCalc extends Calculator {
    override def add(a: Int, b: Int): URIO[Scope, Int] = ZIO.succeed(a + b)
    override def greet(name: String): URIO[Scope, String] = ZIO.succeed(s"hi $name")
  }
  private val calcLayer: ULayer[Calculator] = ZLayer.succeed[Calculator](LiveCalc)

  // A trait whose tool has a typed error `E` — with the default `Failure`, `E` is rendered as an isError result.
  private trait Faily derives DeriveMcp {
    def risky(n: Int): ZIO[Scope, String, Int]
  }
  private object LiveFaily extends Faily {
    override def risky(n: Int): ZIO[Scope, String, Int] = if n < 0 then ZIO.fail("negative!") else ZIO.succeed(n * 2)
  }
  private val failyLayer: ULayer[Faily] = ZLayer.succeed[Faily](LiveFaily)

  // A trait whose typed error has a *custom* `Failure` mapping it to a specific `McpError` (here an auth
  // error -> `McpError.Unauthorized`), demonstrating a consumer overriding the generic default.
  private final case class Denied(reason: String)
  private object Denied {
    given McpToolResponseSchema.Failure[Denied] = d => McpError.Unauthorized(d.reason)
  }
  private trait Guarded derives DeriveMcp {
    def secret(n: Int): ZIO[Scope, Denied, Int]
  }
  private object LiveGuarded extends Guarded {
    override def secret(n: Int): ZIO[Scope, Denied, Int] = if n < 0 then ZIO.fail(Denied("no negatives")) else ZIO.succeed(n)
  }
  private val guardedLayer: ULayer[Guarded] = ZLayer.succeed[Guarded](LiveGuarded)

  // A trait whose tools take the authenticated caller (injected, not decoded from args). The principal is
  // the bare bearer token (an `McpPrincipal`); `unwrap` is that token.
  private trait Secured derives DeriveMcp {
    def whoami(principal: McpPrincipal): URIO[Scope, String]
    def maybeWho(who: Option[McpPrincipal]): URIO[Scope, String]
  }
  private object LiveSecured extends Secured {
    override def whoami(principal: McpPrincipal): URIO[Scope, String] = ZIO.succeed(principal.unwrap)
    override def maybeWho(who: Option[McpPrincipal]): URIO[Scope, String] = ZIO.succeed(who.fold("anon")(_.unwrap))
  }
  private val securedLayer: ULayer[Secured] = ZLayer.succeed[Secured](LiveSecured)

  // A consumer's OWN typed caller: any type with a `McpPrincipalDecoder` is injected + auth-requiring,
  // exactly like `McpPrincipal` — decoded from the bearer token; a token the consumer rejects is a decode failure.
  private final case class Caller(name: String)
  private object Caller {
    given McpPrincipalDecoder[Caller] =
      McpPrincipalDecoder[McpPrincipal].mapOrFailMessage(p => if p.unwrap == "reject" then Left("rejected subject") else Right(Caller(p.unwrap)))
  }
  private trait Typed derives DeriveMcp {
    def hello(caller: Caller): URIO[Scope, String]
    def maybeHello(caller: Option[Caller], punct: String): URIO[Scope, String]
  }
  private object LiveTyped extends Typed {
    override def hello(caller: Caller): URIO[Scope, String] = ZIO.succeed(s"hello ${caller.name}")
    override def maybeHello(caller: Option[Caller], punct: String): URIO[Scope, String] = ZIO.succeed(caller.fold("hello anon")(c => s"hello ${c.name}") + punct)
  }
  private val typedLayer: ULayer[Typed] = ZLayer.succeed[Typed](LiveTyped)

  // A caller type decoded straight from the raw bearer via its PlainTextSchema. The `McpAuth[...]` wrapper is
  // the "inject this, decoded from the bearer" marker; the auto `plainText` given supplies
  // `McpPrincipalDecoder[McpAuth[RawTok]]` from RawTok's PlainTextSchema (a bare `RawTok` param would be a field).
  private final case class RawTok(value: String)
  private object RawTok {
    given PlainTextSchema[RawTok] =
      PlainTextSchema.string.transformOrFail[RawTok](s => if s.startsWith("tok-") then Right(RawTok(s)) else Left(s"not a tok: $s"), _.value)
  }
  private trait Plain derives DeriveMcp {
    def raw(t: McpAuth[RawTok]): URIO[Scope, String]
  }
  private object LivePlain extends Plain {
    override def raw(t: McpAuth[RawTok]): URIO[Scope, String] = ZIO.succeed(t.unwrap.value)
  }
  private val plainServer: URIO[Scope, McpServer] = serverFor(McpTools.empty.add[Plain], ZLayer.succeed[Plain](LivePlain))

  private val cfg: McpServer.Config =
    McpServer.Config(
      supportedVersions = List(API.ProtocolVersion.V2026_07_28),
      capabilities = API.response.ServerCapabilities(None, None, None, None, None, Some(API.response.ServerCapabilities.Tools(None)), None),
      serverInfo = Some(API.Implementation("oxygen-mcp-derive-test", None, "0.1.0", None, None, None)),
      instructions = None,
      discoverTtlMs = 0L,
      listTtlMs = 0L,
      cacheScope = API.response.CacheScope.Private,
      exposeInternalErrors = false,
    )

  private def appliedTools[Api](tools: McpTools[Api], impl: ULayer[Api]): UIO[AppliedMcpTools] =
    ZIO.scoped(tools.toLayer.build.map(_.get[AppliedMcpTools])).provideLayer(impl)

  // The provider is `init`-ed into the test's Scope (not one closed before use) — the correct lifetime.
  private def mkServer(tools: AppliedMcpTools): URIO[Scope, McpServer] =
    McpToolProvider.NoPreFilter.init(tools.arraySeq).orDie.map(McpServer.build(cfg, _))

  private def serverFor[Api](tools: McpTools[Api], impl: ULayer[Api]): URIO[Scope, McpServer] =
    appliedTools(tools, impl).flatMap(mkServer)

  private val calcAppliedTools: UIO[AppliedMcpTools] = appliedTools(McpTools.empty.add[Calculator], calcLayer)
  private val securedAppliedTools: UIO[AppliedMcpTools] = appliedTools(McpTools.empty.add[Secured], securedLayer)
  private val calcServer: URIO[Scope, McpServer] = serverFor(McpTools.empty.add[Calculator], calcLayer)
  private val securedServer: URIO[Scope, McpServer] = serverFor(McpTools.empty.add[Secured], securedLayer)
  private val typedAppliedTools: UIO[AppliedMcpTools] = appliedTools(McpTools.empty.add[Typed], typedLayer)
  private val typedServer: URIO[Scope, McpServer] = serverFor(McpTools.empty.add[Typed], typedLayer)
  private val failyServer: URIO[Scope, McpServer] = serverFor(McpTools.empty.add[Faily], failyLayer)
  private val guardedServer: URIO[Scope, McpServer] = serverFor(McpTools.empty.add[Guarded], guardedLayer)

  private val meta: String = """{ "io.modelcontextprotocol/protocolVersion": "2026-07-28", "io.modelcontextprotocol/clientCapabilities": {} }"""

  // A test bearer principal — the raw token behind the `Bearer ` scheme the HTTP layer strips.
  private def principalOf(token: String): McpPrincipal = McpPrincipal.decodeOption(s"Bearer $token").get
  private val alice: McpPrincipal = principalOf("alice")

  /** Dispatch a `tools/call`. `Left` is an escaped auth (special) error; `Right` is the response envelope. */
  private def callAs(srv: McpServer, name: String, args: String, principal: Option[McpPrincipal]): UIO[Either[McpError.SpecialKind, API.response.RootServerResponse]] = {
    val bodyStr = s"""{ "jsonrpc": "2.0", "id": 1, "method": "tools/call", "params": { "name": "$name", "arguments": $args, "_meta": $meta } }"""
    val parsed: Either[McpError, API.request.RootServerRequest] =
      Json.parse(bodyStr).leftMap(e => McpError.ParseError(e.toString)).flatMap(API.request.RootServerRequest.fromJson(_).leftMap(McpError.InvalidRequest(_)))
    ZIO.scoped {
      ZIO.fromEither(parsed).orDieWith(e => new RuntimeException(e.toString)).flatMap { req =>
        srv.dispatch(req, principal).either
      }
    }
  }

  private def payload(outcome: Either[McpError.SpecialKind, API.response.RootServerResponse]): Option[Json] =
    outcome match
      case Right(success: API.response.SuccessResponse) => Some(success.result.unwrap)
      case _                                            => None

  private def protocolError(outcome: Either[McpError.SpecialKind, API.response.RootServerResponse]): Option[API.response.JsonRpcError] =
    outcome match
      case Right(error: API.response.ErrorResponse) => Some(error.error)
      case _                                        => None

  private def decodeCall(p: Json): Either[String, API.response.CallToolResponse] =
    JsonSchema[API.response.CallToolResponse].jsonCodec.decoder.decodeJsonString(p.showCompact).leftMap(_.toString)

  /** The text content of a (successful) tool result, or throws on any non-success outcome. */
  private def callText(srv: McpServer, name: String, args: String, principal: Option[McpPrincipal]): UIO[List[String]] =
    callAs(srv, name, args, principal).map { outcome =>
      payload(outcome).map(p => decodeCall(p).map(_.content.collect { case API.response.ContentBlock.Text(t, _) => t }).getOrElse(Nil))
        .getOrElse(throw new AssertionError(s"not a success result: $outcome"))
    }

  override def testSpec: TestSpec =
    suite("McpDeriveSpec")(
      test("derives one tool per abstract method, with input schemas") {
        for {
          tools <- calcAppliedTools
        } yield {
          val byName = tools.arraySeq.map(t => t.tool.name -> t.tool).toMap
          assertTrue(
            tools.arraySeq.map(_.tool.name).toSet == Set("add", "greet"),
            byName("add").inputSchema.toString.contains("\"a\""),
            byName("add").inputSchema.toString.contains("\"b\""),
            byName("add").inputSchema.toString.contains("integer"),
            byName("greet").inputSchema.toString.contains("\"name\""),
          )
        }
      },
      test("@mcpDoc flows into the tool description and a param's description") {
        for {
          tools <- calcAppliedTools
        } yield {
          val byName = tools.arraySeq.map(t => t.tool.name -> t.tool).toMap
          assertTrue(
            byName("add").description.contains("adds two integers"),
            byName("greet").description.isEmpty,
            byName("greet").inputSchema.toString.contains("who to greet"),
          )
        }
      },
      test("a derived tool decodes args, invokes the method, and encodes the result") {
        for {
          srv <- calcServer
          add <- callAs(srv, "add", """{ "a": 2, "b": 3 }""", None)
          greet <- callAs(srv, "greet", """{ "name": "bob" }""", None)
        } yield assertTrue(
          payload(add).map(decodeCall) == Some(Right(API.response.CallToolResponse(
            resultType = API.response.ResultType.Complete,
            content = List(API.response.ContentBlock.Text("5", None)),
            structuredContent = None,
            isError = Some(false),
          ))),
          payload(greet).map(decodeCall) == Some(Right(API.response.CallToolResponse(
            resultType = API.response.ResultType.Complete,
            content = List(API.response.ContentBlock.Text("hi bob", None)),
            structuredContent = None,
            isError = Some(false),
          ))),
        )
      },
      test("a bad argument renders an InvalidParams protocol error body") {
        for {
          srv <- calcServer
          bad <- callAs(srv, "add", """{ "a": "not a number", "b": 3 }""", None)
        } yield assertTrue(
          protocolError(bad).exists(e => e.code == RpcErrorCode.InvalidParams.code && e.message.contains("input param 'a'")),
        )
      },
      test("a McpPrincipal param makes the tool require auth and is injected from the caller") {
        for {
          tools <- securedAppliedTools
          srv <- securedServer
          who <- callText(srv, "whoami", "{}", Some(alice))
        } yield {
          val byName = tools.arraySeq.map(t => t.tool.name -> t).toMap
          assertTrue(
            byName("whoami").authType.requiresAuth,
            !byName("maybeWho").authType.requiresAuth,
            !byName("whoami").tool.inputSchema.toString.contains("principal"),
            who == List("alice"),
          )
        }
      },
      test("an auth-required derived tool called with no principal is an Unauthorized (special) error") {
        for {
          srv <- securedServer
          out <- callAs(srv, "whoami", "{}", None)
        } yield assertTrue(
          out match {
            case Left(_: McpError.Unauthorized) => true
            case _                              => false
          },
        )
      },
      test("a param of any type with a McpPrincipalDecoder is an injected, auth-requiring caller") {
        for {
          tools <- typedAppliedTools
          srv <- typedServer
          hi <- callText(srv, "hello", "{}", Some(alice))
          anon <- callAs(srv, "hello", "{}", None)
          bad <- callAs(srv, "hello", "{}", Some(principalOf("reject")))
          maybeAnon <- callText(srv, "maybeHello", "{ \"punct\": \"!\" }", None)
          maybeAlice <- callText(srv, "maybeHello", "{ \"punct\": \"?\" }", Some(alice))
        } yield {
          val byName = tools.arraySeq.map(t => t.tool.name -> t).toMap
          assertTrue(
            byName("hello").authType.requiresAuth,
            !byName("maybeHello").authType.requiresAuth,
            !byName("hello").tool.inputSchema.toString.contains("caller"),
            !byName("maybeHello").tool.inputSchema.toString.contains("caller"),
            byName("maybeHello").tool.inputSchema.toString.contains("punct"),
            hi == List("hello alice"),
            anon == Left(McpError.Unauthorized("authentication required")),
            bad == Left(McpError.Unauthorized("rejected subject")),
            maybeAnon == List("hello anon!"),
            maybeAlice == List("hello alice?"),
          )
        }
      },
      test("FromPlainText decodes the raw bearer through the type's PlainTextSchema") {
        for {
          srv <- plainServer
          ok <- callText(srv, "raw", "{}", Some(principalOf("tok-123")))
          bad <- callAs(srv, "raw", "{}", Some(principalOf("nope")))
        } yield assertTrue(ok == List("tok-123"), bad == Left(McpError.Unauthorized("not a tok: nope")))
      },
      test("an Option[McpPrincipal] param is injected and does not require auth") {
        for {
          srv <- securedServer
          anon <- callText(srv, "maybeWho", "{}", None)
          named <- callText(srv, "maybeWho", "{}", Some(alice))
        } yield assertTrue(anon == List("anon"), named == List("alice"))
      },
      test("a ZIO[Scope, E, A] tool's default Failure renders E as an isError result (model-visible)") {
        for {
          srv <- failyServer
          ok <- callAs(srv, "risky", """{ "n": 3 }""", None)
          bad <- callAs(srv, "risky", """{ "n": -1 }""", None)
        } yield assertTrue(
          payload(ok).map(decodeCall).map(_.map(r => (r.isError, r.content))) ==
            Some(Right((Some(false), List(API.response.ContentBlock.Text("6", None))))),
          payload(bad).map(decodeCall).map(_.map(r => (r.isError, r.content))) ==
            Some(Right((Some(true), List(API.response.ContentBlock.Text("negative!", None))))),
        )
      },
      test("a custom Failure forces the tool's E into a specific (special) McpError") {
        for {
          srv <- guardedServer
          ok <- callAs(srv, "secret", """{ "n": 3 }""", None)
          bad <- callAs(srv, "secret", """{ "n": -1 }""", None)
        } yield assertTrue(
          payload(ok).map(decodeCall).map(_.map(r => (r.isError, r.content))) ==
            Some(Right((Some(false), List(API.response.ContentBlock.Text("3", None))))),
          bad == Left(McpError.Unauthorized("no negatives")),
        )
      },
    )

}
