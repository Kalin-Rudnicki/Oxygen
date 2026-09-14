package oxygen.http.websocket

import oxygen.predef.core.*
import zio.Duration

/** Errors surfaced by [[WebSocketHub]] and the [[WebSocketEvent]] pipeline. Follows the Oxygen error convention (`oxygen.core.error.Error`). */
sealed trait WebSocketError extends Error
object WebSocketError {

  final case class ConnectFailure(cause: Throwable) extends WebSocketError {
    override def errorMessage: Text = Text.fromString("websocket failed to connect")
    override def causes: ArraySeq[Error] = ArraySeq(Error.fromThrowable(cause))
  }

  final case class HandshakeTimeout(after: Duration) extends WebSocketError {
    override def errorMessage: Text = Text.fromString(s"websocket handshake did not complete within $after")
  }

  /** The connection ended before the handshake completed (a refused upgrade, a dead peer, …). */
  final case class HandshakeFailed(info: WebSocketHub.CloseInfo) extends WebSocketError {
    override def errorMessage: Text = Text.fromString(s"websocket connection ended before the handshake completed: $info")
  }

  final case class SendFailure(cause: Throwable) extends WebSocketError {
    override def errorMessage: Text = Text.fromString("websocket send failed")
    override def causes: ArraySeq[Error] = ArraySeq(Error.fromThrowable(cause))
  }

  final case class DecodingFailure(error: String) extends WebSocketError {
    override def errorMessage: Text = Text.fromString(s"failed to decode websocket message: $error")
  }

  final case class ExceptionCaught(cause: Throwable) extends WebSocketError {
    override def errorMessage: Text = Text.fromString("websocket channel raised an exception")
    override def causes: ArraySeq[Error] = ArraySeq(Error.fromThrowable(cause))
  }

  case object Closed extends WebSocketError {
    override def errorMessage: Text = Text.fromString("websocket is closed")
  }

  final case class CloseTimeout(after: Duration) extends WebSocketError {
    override def errorMessage: Text = Text.fromString(s"websocket did not close within $after")
  }

  final case class UnsendableCloseStatus(status: WebSocketCloseStatus) extends WebSocketError {
    override def errorMessage: Text = Text.fromString(s"close code ${status.code} ($status) is receive-only and must never be sent by an endpoint")
  }

  /** The peer closed with a status this endpoint's error type claims, but the reason did not decode into it. */
  final case class UndecodableClose(info: WebSocketHub.CloseInfo, error: String) extends WebSocketError {
    override def errorMessage: Text = Text.fromString(s"websocket closed with $info, but the reason could not be decoded as the endpoint's error type: $error")
  }

  case object UnexpectedContinuation extends WebSocketError {
    override def errorMessage: Text = Text.fromString("received a continuation frame with no fragmented message in progress (protocol violation)")
  }

  final case class InvalidCloseCode(code: Int) extends WebSocketError {
    override def errorMessage: Text = Text.fromString(s"$code is not a valid websocket close code (1000–4999)")
  }

}
