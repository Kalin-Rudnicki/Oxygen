package oxygen.http.websocket

import oxygen.http.websocket.WebSocketEvent.RichData
import oxygen.schema.*
import zio.*
import zio.stream.*

/**
  * One value ↔ one websocket message, in any of the four wire shapes a message can take ([[RichData]]):
  * text or binary, complete (`Const`) or still arriving (`Stream`).
  *
  * Decoding is lenient across `Const`/`Stream` — a codec that wants a whole value collects a stream, and a
  * codec that wants a stream wraps a whole value — and strict across text/binary: a text codec handed a
  * binary message fails (the peer sent the wrong kind of data — 1003 `UnsupportedData` territory).
  *
  * Any `oxygen.schema` type is a text codec out of the box, resolved in the order the rest of `oxygen.http`
  * uses for a body: [[PlainTextSchema]] first (a `String` goes on the wire as itself), else [[JsonSchema]]
  * (the message is the compact JSON encoding).
  */
trait WebSocketCodec[A] {
  def encode(value: A): RichData
  def decode(data: RichData): IO[String, A]
}
object WebSocketCodec extends WebSocketCodecLowPriority {

  /** A whole text message, encoded/decoded through a schema. */
  def fromSchema[A](schema: SchemaLike[A]): WebSocketCodec[A] =
    new WebSocketCodec[A] {
      override def encode(value: A): RichData = RichData.ConstText(schema.encode(value))
      override def decode(data: RichData): IO[String, A] =
        data match
          case RichData.ConstText(text)    => ZIO.fromEither(schema.decode(text))
          case stream: RichData.TextStream => stream.toConst.flatMap { const => ZIO.fromEither(schema.decode(const.text)) }
          case RichData.ConstBinary(bytes) => ZIO.fail(s"expected a text message, received a binary message (${bytes.length} bytes)")
          case _: RichData.BinaryStream    => ZIO.fail("expected a text message, received a (fragmented) binary message")
    }

  given plainText: [A: PlainTextSchema as schema] => WebSocketCodec[A] = fromSchema(schema)

  /** A whole binary message. */
  given bytes: WebSocketCodec[Chunk[Byte]] =
    new WebSocketCodec[Chunk[Byte]] {
      override def encode(value: Chunk[Byte]): RichData = RichData.ConstBinary(value)
      override def decode(data: RichData): IO[String, Chunk[Byte]] =
        data match
          case RichData.ConstBinary(bytes)   => ZIO.succeed(bytes)
          case stream: RichData.BinaryStream => stream.toConst.map(_.bytes)
          case RichData.ConstText(text)      => ZIO.fail(s"expected a binary message, received a text message (${text.length} chars)")
          case _: RichData.TextStream        => ZIO.fail("expected a binary message, received a (fragmented) text message")
    }

  /** A fragmented text message, one fragment per element; received as it arrives. */
  given textStream: WebSocketCodec[UStream[String]] =
    new WebSocketCodec[UStream[String]] {
      override def encode(value: UStream[String]): RichData = RichData.TextStream.fromStrings(value)
      override def decode(data: RichData): IO[String, UStream[String]] =
        data match
          case stream: RichData.TextStream => ZIO.succeed(stream.stream)
          case RichData.ConstText(text)    => ZIO.succeed(ZStream.succeed(text))
          case RichData.ConstBinary(bytes) => ZIO.fail(s"expected a text message, received a binary message (${bytes.length} bytes)")
          case _: RichData.BinaryStream    => ZIO.fail("expected a text message, received a (fragmented) binary message")
    }

  /** A fragmented binary message, one fragment per chunk; received as it arrives. */
  given byteStream: WebSocketCodec[UStream[Byte]] =
    new WebSocketCodec[UStream[Byte]] {
      override def encode(value: UStream[Byte]): RichData = RichData.BinaryStream.fromBytes(value)
      override def decode(data: RichData): IO[String, UStream[Byte]] =
        data match
          case stream: RichData.BinaryStream => ZIO.succeed(stream.stream.flattenChunks)
          case RichData.ConstBinary(bytes)   => ZIO.succeed(ZStream.fromChunk(bytes))
          case RichData.ConstText(text)      => ZIO.fail(s"expected a binary message, received a text message (${text.length} chars)")
          case _: RichData.TextStream        => ZIO.fail("expected a binary message, received a (fragmented) text message")
    }

}
trait WebSocketCodecLowPriority {

  given json: [A: JsonSchema as schema] => WebSocketCodec[A] = WebSocketCodec.fromSchema(schema)

}
