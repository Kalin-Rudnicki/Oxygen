package oxygen.http.websocket

import oxygen.schema.*

/**
  * One value ↔ one websocket Text message.
  *
  * Any `oxygen.schema` type is a codec out of the box, resolved in the same order the rest of `oxygen.http`
  * uses for a streamed body: a [[PlainTextSchema]] is preferred (a `String` goes on the wire as itself),
  * otherwise a [[JsonSchema]] (the message is the compact JSON encoding).
  */
trait WebSocketCodec[A] {
  def encode(value: A): String
  def decode(raw: String): Either[String, A]
}
object WebSocketCodec extends WebSocketCodecLowPriority {

  def fromSchema[A](schema: SchemaLike[A]): WebSocketCodec[A] =
    new WebSocketCodec[A] {
      override def encode(value: A): String = schema.encode(value)
      override def decode(raw: String): Either[String, A] = schema.decode(raw)
    }

  given plainText: [A: PlainTextSchema as schema] => WebSocketCodec[A] = fromSchema(schema)

}
trait WebSocketCodecLowPriority {

  given json: [A: JsonSchema as schema] => WebSocketCodec[A] = WebSocketCodec.fromSchema(schema)

}
