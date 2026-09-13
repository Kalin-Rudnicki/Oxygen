package websocketTesting

/**
  * Minimal wire codec for the spike: one value ↔ one Text frame.
  *
  * Deliberately NOT `oxygen.schema` yet — keeps codec-API risk out of the step whose whole point is a
  * deadlock-free `close`. Swapping this for `oxygen.schema` derivation is a follow-up once the hub works.
  */
trait WsCodec[A] {
  def encode(value: A): String
  def decode(raw: String): Either[String, A]
}
object WsCodec {

  given string: WsCodec[String] = new WsCodec[String] {
    override def encode(value: String): String = value
    override def decode(raw: String): Either[String, String] = Right(raw)
  }

}
