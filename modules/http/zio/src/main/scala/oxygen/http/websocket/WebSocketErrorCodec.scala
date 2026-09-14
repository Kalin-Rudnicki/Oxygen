package oxygen.http.websocket

import java.nio.charset.StandardCharsets
import oxygen.http.websocket.WebSocketHub.CloseInfo
import oxygen.schema.*

/**
  * A websocket endpoint's error type `E` ↔ the Close frame that carries it: the close CODE comes from
  * [[WebSocketCloseCodes]] (`@wsStatusCode`), the close REASON is the error encoded through its schema — the
  * websocket twin of `ResponseCodec.Standard(statusCodes, bodyCodec)`.
  *
  * `decode` answers "was this close one of ours?": `None` for a code this type does not claim (a normal 1000,
  * a foreign 4xxx, a synthesized 1006), `Some(Right(e))` for a decodable `E`, `Some(Left(error))` when the code
  * is ours but the reason isn't (a reason that did not fit, see below, or a mismatched schema).
  *
  * RFC 6455 §5.5.1 caps a Close reason at 123 bytes of UTF-8. An encoding that does not fit is sent as a bare
  * code (no reason); it then decodes as `Left`. Field-heavy error cases should keep their payload small, or
  * carry the detail as a final message before closing.
  */
trait WebSocketErrorCodec[E] {
  def encode(error: E): CloseInfo
  def decode(info: CloseInfo): Option[Either[String, E]]
}
object WebSocketErrorCodec {

  inline val MaxReasonBytes = 123

  final case class Standard[E](
      closeCodes: WebSocketCloseCodes[E],
      schema: SchemaLike[E],
  ) extends WebSocketErrorCodec[E] {

    override def encode(error: E): CloseInfo = {
      val reason: String = schema.encode(error)
      val fits: Boolean = reason.getBytes(StandardCharsets.UTF_8).length <= MaxReasonBytes
      CloseInfo(Some(closeCodes.status(error)), Option.when(fits && reason.nonEmpty)(reason))
    }

    override def decode(info: CloseInfo): Option[Either[String, E]] =
      info.status.filter(closeCodes.expected.contains).map { _ =>
        info.reason match
          case Some(reason) => schema.decode(reason)
          case None         => Left(s"close ${info.status.fold("?")(_.code.toString)} carried no reason (the encoded error did not fit in $MaxReasonBytes bytes?)")
      }

  }

  /** An endpoint with no error type: nothing to encode, and no close is ever "ours". */
  given nothing: WebSocketErrorCodec[Nothing] =
    new WebSocketErrorCodec[Nothing] {
      override def encode(error: Nothing): CloseInfo = error
      override def decode(info: CloseInfo): Option[Either[String, Nothing]] = None
    }

}
