package websocketTesting

import oxygen.meta.{given, *}
import oxygen.predef.core.*
import oxygen.quoted.*
import scala.quoted.*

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
  val category: WebSocketCloseStatus.Category
  val suffix: WebSocketCloseStatus.Suffix
  final def pair: WebSocketCloseStatus.Pair = WebSocketCloseStatus.Pair(category, suffix)
  final def code: Int = category.minInclusive + suffix.unwrap

  /** Some protocol codes are reserved for the *receiving* side to report (no frame ever carries them). */
  def sendable: Boolean
}
object WebSocketCloseStatus {

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Category
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  enum Category(final val minInclusive: Int, final val digit: Int) {
    final val maxExclusive: Int = minInclusive + 1000

    // FIX-PRE-MERGE (KR) : prefix actual names
    case `1xxx` extends Category(1000, 1)
    case `2xxx` extends Category(2000, 2)
    case `3xxx` extends Category(3000, 3)
    case `4xxx` extends Category(4000, 4)

  }
  object Category {

    given strictEnum: StrictEnum[Category] = StrictEnum.derived
    given toExpr: ToExprT[Category] = ToExprT.derived
    val enumValues: Seq[Category] = strictEnum.enumValues

    def option(int: Int): Option[Category] =
      enumValues.find { c => c.minInclusive <= int && int < c.maxExclusive }

    def either(int: Int): Either[String, Category] =
      option(int).toRight { s"Invalid WebsocketCloseStatus.Category ($int), must be 1000 <= _ < 5000`" }

  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Suffix
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  opaque type Suffix = Int
  object Suffix {

    extension (self: Suffix) def unwrap: Int = self

    def applyExpr(intExpr: Expr[Int])(using Quotes): Expr[Suffix] = {
      val intValue: Int = intExpr.evalRequired("Must be a compile-time int value")
      val parsedValue: Suffix = Suffix.either(intValue) match
        case Right(value) => value
        case Left(error)  => report.errorAndAbort(error)
      Expr { parsedValue }
    }

    def option(int: Int): Option[Suffix] =
      Option.when(int >= 0 && int < 1000)(int)

    def either(int: Int): Either[String, Suffix] =
      option(int).toRight { s"Invalid WebsocketCloseStatus.Suffix ($int), must be `0 <= _ < 1000`" }

    def unsafe(int: Int): Suffix = either(int) match
      case Right(value) => value
      case Left(error)  => throw Error(error)

    inline def apply(inline int: Int): Suffix = ${ applyExpr('int) }

  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Pair
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  final case class Pair(category: Category, suffix: Suffix)
  object Pair {

    def applyExpr(intExpr: Expr[Int])(using Quotes): Expr[Pair] = {
      val intValue: Int = intExpr.evalRequired("Must be a compile-time int value")
      val parsedValue: Pair = Pair.either(intValue) match
        case Right(value) => value
        case Left(error)  => report.errorAndAbort(error)
      '{ Pair(${ Expr(parsedValue.category) }, ${ Expr(parsedValue.suffix) }) }
    }

    def option(int: Int): Option[Pair] =
      for {
        category <- Category.option(int)
        suffix <- Suffix.option(int - category.minInclusive)
      } yield Pair(category, suffix)

    def either(int: Int): Either[String, Pair] =
      for {
        category <- Category.either(int)
        suffix <- Suffix.either(int - category.minInclusive)
      } yield Pair(category, suffix)

    inline def apply(inline int: Int): Pair = ${ applyExpr('int) }

  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Sub-Types
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  // =====| 1000–1999 : protocol |=====

  /** Codes defined by the protocol: the assigned [[Protocol1xxx.Known]] values, or [[Protocol1xxx.Other]]. */
  sealed trait Protocol1xxx extends WebSocketCloseStatus
  object Protocol1xxx {

    /**
      * An assigned 1xxx code. 1000–1011 + 1015 are RFC 6455; 1012–1014 were added to the IANA registry
      * afterwards. `sendable = false` marks the codes an endpoint MUST NOT put on the wire — a library
      * synthesizes them locally to describe what happened (no Close frame / TCP dropped / TLS failed).
      */
    sealed abstract class Known(final val code: Int, final val sendable: Boolean) extends Protocol1xxx derives StrictEnum
    object Known {
      private lazy val byCode: Map[Int, Known] = StrictEnum[Known].enumValues.map { known => known.code -> known }.toMap
      def fromCode(code: Int): Option[Known] = byCode.get(code)
    }

    case object NormalClosure extends Known(1000, true)
    case object GoingAway extends Known(1001, true)
    case object ProtocolError extends Known(1002, true)
    case object UnsupportedData extends Known(1003, true)
    case object NoStatusReceived extends Known(1005, false)
    case object AbnormalClosure extends Known(1006, false)
    case object InvalidFramePayloadData extends Known(1007, true)
    case object PolicyViolation extends Known(1008, true)
    case object MessageTooBig extends Known(1009, true)
    case object MandatoryExtension extends Known(1010, true)
    case object InternalServerError extends Known(1011, true)
    case object ServiceRestart extends Known(1012, true)
    case object TryAgainLater extends Known(1013, true)
    case object BadGateway extends Known(1014, true)
    case object TlsHandshake extends Known(1015, false)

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
