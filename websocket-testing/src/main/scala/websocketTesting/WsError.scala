package websocketTesting

import oxygen.predef.core.*
import zio.Duration

/** Errors surfaced by [[WebSocketHub]]. Follows the Oxygen error convention (`oxygen.core.error.Error`). */
sealed trait WsError extends Error
object WsError {

  final case class ConnectFailure(cause: Throwable) extends WsError {
    override def errorMessage: Text = Text.fromString("websocket failed to connect")
    override def causes: ArraySeq[Error] = ArraySeq(Error.fromThrowable(cause))
  }

  final case class HandshakeTimeout(after: Duration) extends WsError {
    override def errorMessage: Text = Text.fromString(s"websocket handshake did not complete within $after")
  }

  final case class SendFailure(cause: Throwable) extends WsError {
    override def errorMessage: Text = Text.fromString("websocket send failed")
    override def causes: ArraySeq[Error] = ArraySeq(Error.fromThrowable(cause))
  }

  final case class DecodingFailure(raw: String, error: String) extends WsError {
    override def errorMessage: Text = Text.fromString(s"failed to decode websocket message: $error\n\n$raw")
  }

  final case class ExceptionCaught(cause: Throwable) extends WsError {
    override def errorMessage: Text = Text.fromString("websocket channel raised an exception")
    override def causes: ArraySeq[Error] = ArraySeq(Error.fromThrowable(cause))
  }

  case object Closed extends WsError {
    override def errorMessage: Text = Text.fromString("websocket is closed")
  }

  final case class CloseTimeout(after: Duration) extends WsError {
    override def errorMessage: Text = Text.fromString(s"websocket did not close within $after")
  }

  final case class UnsendableCloseStatus(status: WebSocketCloseStatus) extends WsError {
    override def errorMessage: Text = Text.fromString(s"close code ${status.code} ($status) is receive-only and must never be sent by an endpoint")
  }

  final case class UnsupportedBinaryFrame(bytes: Int, isFinal: Boolean) extends WsError {
    override def errorMessage: Text = Text.fromString(s"received a binary frame ($bytes bytes, isFinal=$isFinal) but the hub's codec is text-only")
  }

  case object UnexpectedContinuation extends WsError {
    override def errorMessage: Text = Text.fromString("received a continuation frame with no fragmented message in progress (protocol violation)")
  }

  final case class InvalidCloseCode(code: Int) extends WsError {
    override def errorMessage: Text = Text.fromString(s"$code is not a valid websocket close code (1000–4999)")
  }

}
