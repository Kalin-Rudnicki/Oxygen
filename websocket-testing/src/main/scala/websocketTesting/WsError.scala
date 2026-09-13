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

}
