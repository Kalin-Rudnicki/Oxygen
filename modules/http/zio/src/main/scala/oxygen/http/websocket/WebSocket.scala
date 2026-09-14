package oxygen.http.websocket

import oxygen.http.websocket.WebSocketHub.CloseInfo
import zio.*

/**
  * A websocket endpoint, as the return type of an `Api` trait method:
  *
  * {{{
  *   @route.get("/ws/chat/%")
  *   def chat(@param.path room: RoomId): WebSocket[ChatError, ClientMsg, ServerMsg]
  * }}}
  *
  * The same signature is read from both ends, so the type parameters are named from the peer roles rather
  * than send/receive: `ClientMsg` is what the client sends, `ServerMsg` is what the server sends, and `E` is the
  * error either side can end the conversation with — carried in the Close frame via [[WebSocketErrorCodec]].
  *
  * One sealed type, two faces, and it is always clear which is in hand:
  *   - a server implementation RETURNS a [[WebSocket.Server]], built with [[WebSocket.make]] /
  *     [[WebSocket.succeed]] — it holds the per-connection behaviour and exposes nothing else;
  *   - a derived client RETURNS a [[WebSocket.Client]] — `hub` to drive the connection by hand, `handle` for
  *     the scripted form. `client` narrows to it.
  */
sealed trait WebSocket[+E, ClientMsg, ServerMsg] {

  /** The client face. Total on a derived client; a server-built value has no connection to offer (yet — see [[WebSocket.Server.client]]). */
  def client: WebSocket.Client[E, ClientMsg, ServerMsg]

}
object WebSocket {

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Server
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /**
    * The server face: everything that happens on one connection, from a hub the derivation attaches once the
    * handshake completes. Failing with `E` closes the connection with the encoded error; returning closes it
    * normally (1000) if the handler did not already; a defect closes it with 1011.
    */
  final class Server[+E, ClientMsg, ServerMsg] private[http] (
      private[http] val run: WebSocketHub[ServerMsg, ClientMsg] => ZIO[Scope, E, Unit],
  ) extends WebSocket[E, ClientMsg, ServerMsg] {

    // TODO (KR) : in-memory loopback — wire two hubs back to back so a server-built websocket is testable with no server
    override def client: WebSocket.Client[E, ClientMsg, ServerMsg] =
      new WebSocket.Client[E, ClientMsg, ServerMsg](
        ZIO.dieMessage("WebSocket.Server#client: connecting to a server-built websocket in memory is not implemented yet"),
        _ => None,
      )

  }

  /** Handshake-time init (auth, lookups, resource acquisition in the CONNECTION scope), then the per-connection handler. */
  def make[E, A, ClientMsg, ServerMsg](init: ZIO[Scope, E, A])(handle: (A, WebSocketHub[ServerMsg, ClientMsg]) => ZIO[Scope, E, Unit]): WebSocket.Server[E, ClientMsg, ServerMsg] =
    new WebSocket.Server[E, ClientMsg, ServerMsg](hub => init.flatMap(handle(_, hub)))

  /** No init: accept every connection. */
  def succeed[E, ClientMsg, ServerMsg](handle: WebSocketHub[ServerMsg, ClientMsg] => ZIO[Scope, E, Unit]): WebSocket.Server[E, ClientMsg, ServerMsg] =
    new WebSocket.Server[E, ClientMsg, ServerMsg](handle)

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Client
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /** The client face: connect and get a hub, or run a script against one. */
  final class Client[+E, ClientMsg, ServerMsg] private[http] (
      private val connect: ZIO[Scope, WebSocketError, WebSocketHub[ClientMsg, ServerMsg]],
      private val decodeClose: CloseInfo => Option[Either[String, E]],
  ) extends WebSocket[E, ClientMsg, ServerMsg] {

    override def client: WebSocket.Client[E, ClientMsg, ServerMsg] = this

    /** Connect and hand back the hub; closed when the `Scope` closes, or earlier by `hub.close`. */
    def hub: ZIO[Scope, WebSocketError, WebSocketHub[ClientMsg, ServerMsg]] = connect

    /**
      * Connect, run `f`, then close (if `f` did not) and report how the conversation ended: a peer close that
      * decodes as `E` fails with it, one that claims `E`'s code but does not decode fails
      * [[WebSocketError.UndecodableClose]], anything else (our own close, a normal close, a foreign code) is a success.
      */
    def handle[R](f: WebSocketHub[ClientMsg, ServerMsg] => ZIO[R & Scope, WebSocketError, Unit]): ZIO[R & Scope, E | WebSocketError, Unit] =
      for {
        hub <- connect
        _ <- f(hub)
        _ <- hub.close
        info <- hub.awaitClosed
        _ <- decodeClose(info) match
          case Some(Right(error)) => ZIO.fail(error)
          case Some(Left(reason)) => ZIO.fail(WebSocketError.UndecodableClose(info, reason))
          case None               => ZIO.unit
      } yield ()

  }

}
