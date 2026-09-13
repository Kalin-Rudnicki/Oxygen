# WebSockets in `oxygen-http` — integration proposals

> Status: **proposals, nothing decided** (OFF-658). Module: `modules/http/zio` (oxygen-http).
> The core types already live in `oxygen.http.websocket` (`WebSocketEvent`, `WebSocketCloseStatus`,
> `WebSocketHub`, `WebSocketCodec`, `WebSocketError`) and are exercised by the ephemeral
> `websocket-testing` project (nine-scenario matrix). This doc is about the next step: how a websocket
> becomes an **endpoint** of an `Api` trait — derived for the server AND the client — instead of a
> hand-mounted zio-http route.

## 0. What the existing derivation forces

Facts about `oxygen-http` as it is today (all verified in code):

- **One trait, two derivations.** `DeriveEndpoints[Api]` (server, `.jvm`) and `DeriveClient[Api]`
  (client, cross) both walk the same `ApiRepr` → `RouteRepr` per method. The trait method signature is
  the *only* shared contract, so whatever a websocket endpoint looks like, it is **one method signature**
  that both sides must be able to honour.
- **The endpoint kind is dispatched on the return type**, not on the annotation. `RouteRepr.derive`
  matches `ZIO[Any|Scope, E, A]` → `ReturningZIO`, `ServerSentEvents[E, A]` → `ReturningSSE`,
  `LineStream[E, A]` → `ReturningLines`. The `@route.*` annotation only contributes method + path.
- **Server side: an endpoint ends in a `Response`.** `DerivedServerEndpointImpl.convertSuccess` is
  `(In, ServerErrorConfig) => URIO[Scope, Response]`, and `CompiledEndpoints.toRoutes` passes that
  response to zio-http **untouched** (it only logs the status). A `zio.http.WebSocketApp#toResponse`
  *is* a `Response` (101 + the socket handler attached), so a websocket fits the server pipeline with
  no change to routing or `AppliedEndpoint`.
- **Client side: an endpoint ends in `Client.send(SendRequest, extras): RIO[Scope, Response]`.** A
  websocket needs a *different* entry point — `ZClient.socket(...)` / `WebSocketApp.connect(url,
  headers)` — so `oxygen.http.client.Client` needs one new method. Everything upstream of it (the
  `RequestCodec[In]` that encodes path / query / headers) is reusable as-is: a websocket handshake
  is a `GET` with path, query and headers, and **no body**.
- **The streaming precedent is `ServerSentEvents[E, A]`.** One value type with two faces: the server
  builds it (`ServerSentEvents.make(init)(stream)`), the client consumes it (`toStream` / `handle`),
  and the derivations wrap/unwrap the same `raw: ZIO[Scope, E, UStream[…]]`. The websocket design
  below is that pattern with two message directions and a connection instead of a stream.
- Schema: `ResponseBodySchema` is `Empty | Single | ServerSentEvents | LineStream`, mirrored in the
  compiled spec (`RawCompiledBody`). A websocket adds one more case on both.

Two things are **not** verified yet and matter (see §5 "Verify in the testing project first"):
what the client observes when the server answers the upgrade with a plain HTTP error, and whether the
Scala.js `ZClient` driver can open a socket at all (it exposes `socket`, support unknown).

### The shape this forces (and the one it rules out)

Because the client *calls* the trait method and must get the connection *out* of the call, the
websocket has to be the method's **return value**. "Inject the hub as a parameter"
(`def chat(room: RoomId, hub: WebSocketHub[…]): UIO[Unit]`) reads nicely on the server but has no
client meaning — the client has no hub to pass in. So: **return type, one value type, two faces**,
exactly like SSE. The proposals differ in *what* that value type is and how much the derivation does.

---

## Proposal A — `WebSocket[E, ClientMsg, ServerMsg]` as a derived endpoint kind  ⭐ recommended

The SSE pattern, extended to two directions.

### A.1 The trait (shared, cross)

```scala
trait ChatApi derives DeriveClient {

  @route.get("/ws/chat/%")      // the handshake IS a GET; the macro rejects any other fixed method
  def chat(
      @param.path room: RoomId,
      @param.header authorization: UserToken,   // JVM-to-JVM fine; browsers can't set headers (parked)
  ): WebSocket[ChatError, ChatApi.ClientMsg, ChatApi.ServerMsg]

}
object ChatApi {
  enum ClientMsg derives JsonSchema { case Say(text: String); case Leave }
  enum ServerMsg derives JsonSchema { case Said(who: UserId, text: String); case Joined(who: UserId) }
}
```

- Type params are named from the **peer roles**, not send/receive, because the trait is read from both
  sides: `ClientMsg` is what the client sends, `ServerMsg` is what the server sends. The hub is then
  `WebSocketHub[ClientMsg, ServerMsg]` on the client and `WebSocketHub[ServerMsg, ClientMsg]` on the
  server — `WebSocketHub[Send, Receive]` stays as it is.
- Message codecs are summoned at macro time the way `ReturningSSE.successSchema` does it —
  `PlainTextSchema` first, else `JsonSchema` — and wrapped with `WebSocketCodec.fromSchema`. The schema
  (not just the codec) is kept so the compiled API spec can reference the message types.
- `E` is the **pre-upgrade** error: "the server refused the connection at the HTTP layer" (auth,
  room not found, …). It gets a normal error `Response` via the existing `ResponseCodec[E]` /
  `StatusCodes[E]` machinery, so an auth failure is a real `401`, never a 1008 after a pointless
  upgrade. Post-upgrade problems are not `E`; they are `WebSocketError` / close codes on the hub.
- `@param.body` on a websocket method is a compile error (a handshake has no body). Everything else
  (`@param.path/query/header`, `@param.method`-less) works unchanged through `RequestCodec[In]`.

### A.2 The value type — one class, two faces

```scala
final class WebSocket[+E, ClientMsg, ServerMsg] private (private[http] val repr: WebSocket.Repr[E, ClientMsg, ServerMsg]) {

  // ===== client face =====

  /** Connect and hand back the hub; the hub is closed when the Scope closes (or earlier, by `close`). */
  def hub: ZIO[Scope, E, WebSocketHub[ClientMsg, ServerMsg]]

  /** Connect, run `f` against the hub, close. The lean form. */
  def handle[R](f: WebSocketHub[ClientMsg, ServerMsg] => URIO[R & Scope, Unit]): ZIO[R & Scope, E, Unit]

  /** Escape hatch: your own zio-http handler on the raw channel (no hub, no codecs). */
  def raw(app: WebSocketApp[Any]): ZIO[Scope, E, Unit]

}
object WebSocket {

  // ===== server face (what an impl returns) =====

  /** Handshake-time init (auth, lookups, resource acquisition), THEN the per-connection handler. */
  def make[E, A, C, S](init: ZIO[Scope, E, A])(handle: (A, WebSocketHub[S, C]) => URIO[Scope, Unit]): WebSocket[E, C, S]

  /** No init: accept every handshake. */
  def succeed[C, S](handle: WebSocketHub[S, C] => URIO[Scope, Unit]): WebSocket[Nothing, C, S]

  /** Escape hatch: a raw zio-http app (no hub, no codecs). Same shape as `HttpRoute` for plain routes. */
  def raw[E, C, S](init: ZIO[Scope, E, WebSocketApp[Any]]): WebSocket[E, C, S]

  private[http] sealed trait Repr[+E, C, S]
  private[http] object Repr {
    final case class Server[E, A, C, S](init: ZIO[Scope, E, A], handle: (A, WebSocketHub[S, C]) => URIO[Scope, Unit]) extends Repr[E, C, S]
    final case class Client[E, C, S](connect: ZIO[Scope, E, WebSocketHub[C, S]]) extends Repr[E, C, S]
  }

}
```

This is the `MyWebsocketBuilder.make { _ => ??? }` shape on the server, and on the client the caller
"receives a builder": `.hub` to just get a hub, `.handle` for the scripted form, `.raw` for a custom
app. The names are placeholders (see open questions).

**Server impl** (the `Live*Api` in the web-server app):

```scala
final case class LiveChatApi(rooms: RoomService, auth: AuthService) extends ChatApi {

  override def chat(room: RoomId, authorization: UserToken): WebSocket[ChatError, ClientMsg, ServerMsg] =
    WebSocket.make {
      for {
        user <- auth.require(authorization)             // fails ChatError.Unauthorized -> HTTP 401, no upgrade
        sub  <- rooms.subscribe(room, user)             // Scope = the CONNECTION scope, not the request scope
      } yield (user, sub)
    } { case ((user, sub), hub) =>
      sub.events.mapZIO { e => hub.send(ServerMsg.from(e)) }.runDrain
        .race(hub.receiveStream.runForeach { case ClientMsg.Say(t) => rooms.say(room, user, t); case ClientMsg.Leave => hub.close })
    }

}
```

**Client** (a UI page, a CLI, another service):

```scala
ZIO.serviceWithZIO[ChatApi] { api =>
  api.chat(room, token).handle { hub =>
    hub.send(ClientMsg.Say("hi")) *> hub.receiveStream.runForeach(render)
  }
}
```

### A.3 Server-side semantics (the part that needs deciding, not just building)

| Moment | What happens | Why |
|---|---|---|
| request decode fails | existing `convertError` path (400 / 401) | unchanged |
| `init` fails with `E` | **plain HTTP error response**, encoded by `ResponseCodec[E]`; no upgrade | the client's `E` is decodable exactly like any endpoint |
| `init` succeeds | `WebSocketApp#toResponse` (101) is returned; the socket handler owns the connection | zio-http passes the response through `toRoutes` untouched |
| handler completes normally | if the hub is still open → `close(NormalClosure)` | a returned handler must not leave a zombie socket (observed zio-http behaviour: it does not close the channel itself) |
| handler dies (defect) | log, `close(InternalServerError /*1011*/)` | the `/ws/4 crash` finding: today the peer just hangs |
| handler interrupted (server shutdown) | `close(GoingAway /*1001*/)` | RFC-correct "server going down" |
| peer closes / vanishes | hub reports `CloseInfo`; handler's `receive*` fail `Closed`; handler is interrupted once `Unregistered` is seen | the hub already does this on the client side |

**The scope landmine.** `init` acquires things the *connection* needs (a room subscription, a DB
lease). The request `Scope` closes once the `Response` is produced — *before* the socket handler runs
to completion — so `init` must NOT run in the request scope. The wrapper makes its own `Scope`, runs
`init` in it, and the socket handler's `ensuring` closes it (with the connection's `Exit`). Edge to
verify: an upgrade that never completes (`HandshakeTimeout`) still runs the handler (zio-http delivers
the event to the installed handler), so the scope still closes — check this in the testing project.

**The server hub.** `WebSocketHub` is currently client-constructed via `connect`. The core (channel,
inbound queue, `closed` promise, `closeRequested`, the exhaustive `onEvent` loop) is side-agnostic;
`connect` is the only client-specific piece. Refactor into `WebSocketHub.attach(channel, config)`
(used inside the server's `Handler.webSocket { channel => … }` and by `connect` itself). The event
loop runs as the handler's main fiber exactly as today; the user's `handle` runs as a child forked
under the connection scope, and the wrapper races it with the hub's `awaitClosed`.

### A.4 Derivation changes (mechanical, mirrors SSE)

| Layer | Change |
|---|---|
| `core.generic.RouteRepr` | `ReturningWebSocket[Api]` matched on `'[WebSocket[e, c, s]]`; `clientMsgSchema` / `serverMsgSchema` summoned plain-then-json; fail if the fixed method is not `GET`/`ANY` or a `@param.body` is present |
| `server.generic.EndpointRepr` | `FromWebSocket` → `DerivedServerEndpointImpl.FromWebSocket[Api, In, E, C, S]` |
| `server.generic.DerivedServerEndpointImpl` | `FromWebSocket.convertSuccess` = run `impl(api, in).repr` (must be `Repr.Server`; `Repr.Client` here is a defect), apply the A.3 table, return `toResponse` |
| `client.generic.EndpointRepr` | `FromWebSocket` → `DerivedClientEndpointImpl.FromWebSocket[In, E, C, S]`, `Out = WebSocket[E, C, S]` |
| `client.generic.DerivedClientEndpointImpl` | `makeOut` builds `WebSocket.Repr.Client(connect)`: encode `In` with `requestCodec`, call the new `Client.connect`, non-101 → decode `E` via `errorResponseCodec`, infra failures through `ClientErrorHandler[E]` like SSE |
| `client.Client` | `def connect(request: SendRequest, app: WebSocketApp[Any], extras: RequestExtras): RIO[Scope, Response]`; `ZioHttpClient` implements it with `rawClient.client.socket(...)`, mapping `http(s)` → `ws(s)` on the configured base URL |
| `schema` | `ResponseBodySchema.WebSocket(clientMsg: AnySchema, serverMsg: AnySchema)` + `RawCompiledBody.WebSocket(clientRef, serverRef)`; expected status `101`; UI rendering later |
| `websocket.WebSocketHub` | `attach` (server) + `connect` (client) share the core; add the A.3 close-on-exit guards |
| `websocket.WebSocket` (new) | the value type from A.2 |

Rough size: ~8 files touched, 1–2 new. The derivation work is the SSE diff with the direction doubled;
the new thinking is all in A.3.

### A.5 Bonus that falls out: in-memory loopback

Because `WebSocket.Repr.Server` carries the whole server behaviour, `ws.hub` on a *server-built* value
can be implemented by wiring two hubs back-to-back over an in-memory channel pair instead of dying.
That gives `LiveChatApi(...).chat(room, token).handle { hub => … }` as a **test with no server**, the
way an SSE impl's `toStream` is directly consumable. Not required for v1; it is why the two faces
should be one type rather than two.

---

## Proposal B — `WebSocketRoute`: mount a raw app as an endpoint (no derivation)

The websocket cousin of the existing `HttpRoute` factory:

```scala
object WebSocketRoute {
  def apply(apiName: Option[String], endpointName: String, path: List[String], doc: Option[String])(
      app: WebSocketApp[Any],
  ): AppliedEndpoint   // GET + const path, `toResponse` as the handler, 101 in the schema
}
```

Client side: `WebSocketHub.connect(url, config)` directly — what `websocket-testing` does today.

- **Pros:** a few dozen lines; usable the day it lands; the server half of Proposal A produces the
  same `AppliedEndpoint`, so nothing is thrown away.
- **Cons:** no trait, no typed client, no path/query params, no message types in the spec, and the
  URL is a string on the client. It is the escape hatch, not the integration.

Worth doing **first** regardless of A, as A's step 0 and as the permanent "I need the raw channel"
door (A.2's `WebSocket.raw` is the same thing inside the derivation).

---

## Proposal C — protocol object instead of two type params (variant of A)

Same derivation as A, but the endpoint names a **protocol type** rather than two message types:

```scala
trait ChatProtocol derives WebSocketProtocol {
  type ClientMsg = ChatApi.ClientMsg
  type ServerMsg = ChatApi.ServerMsg
}

@route.get("/ws/chat/%")
def chat(@param.path room: RoomId): WebSocket[ChatError, ChatProtocol]
```

`WebSocketProtocol[P]` is a typeclass (derivable) carrying both codecs plus the per-protocol knobs
that have no home in A's signature: heartbeat/idle timeout, max message size, the `WebSocketConfig`
(forward close/pong frames), a close-code mapping for typed handler failures. The protocol also gets
a stable name in the compiled spec.

- **Pros:** one type param; config travels with the protocol rather than with every endpoint; the
  spec can show "endpoint speaks `ChatProtocol`".
- **Cons:** one more concept to learn before the first websocket works; the type-member plumbing
  (`P#ClientMsg`) makes the macro and the hub types noisier; premature until there are ≥ 2 knobs
  that really vary per protocol.

Recommendation: **build A; keep C as the upgrade path.** If the knobs appear, `WebSocket[E, C, S]`
can grow a `using WebSocketConfigFor[C, S]`-style given without changing trait signatures.

---

## Rejected shapes (for the record)

- **Hub as a method parameter** — asymmetric; the client cannot call it (§0).
- **Annotation-only (`@route.webSocket(url)` deciding the kind)** — breaks the "kind comes from the
  return type" invariant every other endpoint kind follows, and the return type still has to be
  *something* the client can use. A `@route.webSocket` **alias for GET** is fine as sugar later, but
  it must not be the discriminator.
- **Two different types for the two faces (`ServerWebSocket` returned by impls, `ClientWebSocket`
  seen by callers)** — impossible: one trait, one signature.

---

## Cross-cutting notes

- **Middleware.** `RequestMiddleware` runs before the upgrade, so header-based auth middleware works
  unchanged. A `ResponseMiddleware` that rewrites bodies/headers must leave a `101` alone; document
  and skip on `Status.SwitchingProtocols` in the compiled-endpoints wrapper.
- **Scala.js client.** The package compiles on JS today, and `ZClient` on JS declares `socket`, but the
  fetch-based driver almost certainly cannot honour it. Browser support means a `dom.WebSocket`-backed
  `Client.connect` in `.js/…/RawClientPlatformSpecificImpl` — a later step, but A's `Client.connect`
  is the seam it plugs into.
- **Browser auth (parked 🅿️).** Browsers cannot set handshake headers; the trait in A.1 works
  JVM-to-JVM. The browser story is auth-as-first-message or a query-param ticket; the `init` /
  `handle` split in A.2 is where a "first message must be `Auth`" step would live.
- **Compiled API spec.** One new body case each in `ResponseBodySchema` and `RawCompiledBody`; the UI
  spec page renders it as "websocket: client → `X`, server → `Y`" (follow-up to the http-docs plan).

## 5. Verify in the testing project first

`websocket-testing` stays the acceptance harness. Before (or while) building A, use it to answer:

1. **Refused upgrade.** Server answers the handshake with a `401` + JSON body: does the zio-http client
   return the `Response` (decodable `E`) or fail with a handshake exception (body lost)? If lost, the
   fallback is the already-noted `Oxygen-Error-Case` header idea, or accept that `E` decodes from
   status only.
2. **Handshake never completes.** Does the installed handler still see `HandshakeTimeout` +
   `Unregistered`, i.e. does the connection scope from A.3 always close?
3. **Base-URL scheme.** `Client.Config` holds `http(s)://…`; confirm `ZClient.socket` accepts it or
   needs `ws(s)://` rewritten.
4. **Zombie guard.** Add `/ws/7` (handler returns without closing → expect 1000) and `/ws/8` (handler
   defect → expect 1011) once the A.3 guards exist.

Then migrate the harness itself: `ServerApp`'s six apps become a `WebSocketTestingApi` trait
(`WebSocket[Nothing, String, String]` per route, plus a `/ws/9` whose `init` fails → HTTP error),
`LiveWebSocketTestingApi` implements it, and `ClientApp`'s commands switch from
`WebSocketHub.connect(url)` to `api.echo().hub`. The nine scenario outputs must stay byte-identical —
that is the regression bar for the derivation.

## Suggested order

1. **B** (`WebSocketRoute`) + the `WebSocketHub.attach` refactor + the A.3 close-on-exit guards —
   small, immediately usable, de-risks the server hub.
2. Answer §5 items 1–3 in the harness.
3. **A** end to end, migrating the harness to the derived trait as the proof.
4. Spec/UI, Scala.js `Client.connect`, then revisit **C** only if per-protocol knobs pile up.
