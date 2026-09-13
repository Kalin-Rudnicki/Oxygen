package websocketTesting

/**
  * An RFC 6455 §7.4 websocket close code — NOT an HTTP status. A 16-bit value carried in a Close frame,
  * partitioned by range according to who owns the meaning:
  *
  *   - 1000–1999 [[WebSocketCloseStatus.Protocol1xxx]] — defined by the protocol (RFC 6455 + IANA registry)
  *   - 2000–2999 [[WebSocketCloseStatus.Reserved2xxx]] — reserved for future protocol use, nothing assigned
  *   - 3000–3999 [[WebSocketCloseStatus.Registered3xxx]] — libraries / frameworks / applications, IANA-registered
  *   - 4000–4999 [[WebSocketCloseStatus.Private4xxx]] — private use; endpoints agree between themselves
  *
  * 0–999 and 5000+ are not valid close codes: [[WebSocketCloseStatus.fromCode]] rejects them. Only
  * `Protocol1xxx` has assigned values, so only it splits into `Known` / `Other`.
  */
sealed trait WebSocketCloseStatus {
  def code: Int

  /** Some protocol codes are reserved for the *receiving* side to report (no frame ever carries them). */
  def sendable: Boolean
}
object WebSocketCloseStatus {

  // =====| 1000–1999 : protocol |=====

  /** Codes defined by the protocol. Assigned values are [[Protocol1xxx.Known]]; the rest are [[Protocol1xxx.Other]]. */
  sealed trait Protocol1xxx extends WebSocketCloseStatus
  object Protocol1xxx {

    /**
      * The assigned 1xxx codes. 1000–1011 + 1015 are RFC 6455; 1012–1014 were added to the IANA registry
      * afterwards. `sendable = false` marks the codes an endpoint MUST NOT put on the wire — a library
      * synthesizes them locally to describe what happened (no Close frame / TCP dropped / TLS failed).
      */
    enum Known(final val code: Int, final val sendable: Boolean) extends Protocol1xxx {
      case NormalClosure extends Known(1000, true)
      case GoingAway extends Known(1001, true)
      case ProtocolError extends Known(1002, true)
      case UnsupportedData extends Known(1003, true)
      case NoStatusReceived extends Known(1005, false)
      case AbnormalClosure extends Known(1006, false)
      case InvalidFramePayloadData extends Known(1007, true)
      case PolicyViolation extends Known(1008, true)
      case MessageTooBig extends Known(1009, true)
      case MandatoryExtension extends Known(1010, true)
      case InternalServerError extends Known(1011, true)
      case ServiceRestart extends Known(1012, true)
      case TryAgainLater extends Known(1013, true)
      case BadGateway extends Known(1014, true)
      case TlsHandshake extends Known(1015, false)
    }
    object Known {
      val all: Seq[Known] = Known.values.toSeq
      def fromCode(code: Int): Option[Known] = all.find(_.code == code)
    }

    /** A 1xxx code the protocol has not assigned (1004, 1016–1999). */
    final case class Other private[WebSocketCloseStatus] (code: Int) extends Protocol1xxx {
      override def sendable: Boolean = true
    }

  }

  // =====| 2000–2999 : reserved |=====

  final case class Reserved2xxx private[WebSocketCloseStatus] (code: Int) extends WebSocketCloseStatus {
    override def sendable: Boolean = true
  }

  // =====| 3000–3999 : registered (libraries / frameworks / applications) |=====

  final case class Registered3xxx private[WebSocketCloseStatus] (code: Int) extends WebSocketCloseStatus {
    override def sendable: Boolean = true
  }

  // =====| 4000–4999 : private use |=====

  final case class Private4xxx private[WebSocketCloseStatus] (code: Int) extends WebSocketCloseStatus {
    override def sendable: Boolean = true
  }

  // =====| construction |=====

  /** The only way to build a range case: validates the range, and resolves 1xxx to `Known` where assigned. */
  def fromCode(code: Int): Option[WebSocketCloseStatus] =
    code match
      case c if c >= 1000 && c <= 1999 => Some(Protocol1xxx.Known.fromCode(c).getOrElse(Protocol1xxx.Other(c)))
      case c if c >= 2000 && c <= 2999 => Some(Reserved2xxx(c))
      case c if c >= 3000 && c <= 3999 => Some(Registered3xxx(c))
      case c if c >= 4000 && c <= 4999 => Some(Private4xxx(c))
      case _                           => None

}
