package oxygen.http.websocket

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
  * A status is a [[WebSocketCloseStatus.Category]] (the thousands) + a [[WebSocketCloseStatus.Suffix]] (0–999);
  * `code` is derived. 0–999 and 5000+ are not valid close codes: [[WebSocketCloseStatus.fromCode]] rejects
  * them at runtime, and the `inline` `apply` / `Pair(…)` / `Suffix(…)` reject a bad literal at compile time.
  * Only `Protocol1xxx` has assigned values, so only it splits into `Known` / `Other`.
  */
sealed trait WebSocketCloseStatus {

  val category: WebSocketCloseStatus.Category
  val suffix: WebSocketCloseStatus.Suffix
  final def pair: WebSocketCloseStatus.Pair = WebSocketCloseStatus.Pair(category, suffix)
  final def code: Int = category.minInclusive + suffix.unwrap

  /** Some protocol codes are reserved for the *receiving* side to report (no frame ever carries them). */
  def sendable: Boolean

  override final def toString: String = s"WebSocketCloseStatus($code)"

}
object WebSocketCloseStatus {

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Category
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  enum Category(final val minInclusive: Int, final val digit: Int) {
    final val maxExclusive: Int = minInclusive + 1000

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
      option(int).toRight { s"Invalid WebsocketCloseStatus.Category ($int), must be `1000 <= _ < 5000`" }

  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Suffix
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  opaque type Suffix = Int
  object Suffix {

    extension (self: Suffix) def unwrap: Int = self

    given toExpr: ToExprT[Suffix] = ToExprT.int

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

    /** Trusted literals only (e.g. the `Known` case objects below, which can't expand the macro in this file). */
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
  sealed trait Protocol1xxx extends WebSocketCloseStatus {
    override final val category: Category = Category.`1xxx`
  }
  object Protocol1xxx {

    /**
      * An assigned 1xxx code. 1000–1011 + 1015 are RFC 6455; 1012–1014 were added to the IANA registry
      * afterwards. `sendable = false` marks the codes an endpoint MUST NOT put on the wire — a library
      * synthesizes them locally to describe what happened (no Close frame / TCP dropped / TLS failed).
      */
    sealed abstract class Known(final val suffix: Suffix, final val sendable: Boolean) extends Protocol1xxx derives StrictEnum
    object Known {
      private lazy val bySuffix: Map[Suffix, Known] = StrictEnum[Known].enumValues.map { known => known.suffix -> known }.toMap
      def fromSuffix(suffix: Suffix): Option[Known] = bySuffix.get(suffix)
    }

    case object NormalClosure extends Known(Suffix.unsafe(0), true)
    case object GoingAway extends Known(Suffix.unsafe(1), true)
    case object ProtocolError extends Known(Suffix.unsafe(2), true)
    case object UnsupportedData extends Known(Suffix.unsafe(3), true)
    case object NoStatusReceived extends Known(Suffix.unsafe(5), false)
    case object AbnormalClosure extends Known(Suffix.unsafe(6), false)
    case object InvalidFramePayloadData extends Known(Suffix.unsafe(7), true)
    case object PolicyViolation extends Known(Suffix.unsafe(8), true)
    case object MessageTooBig extends Known(Suffix.unsafe(9), true)
    case object MandatoryExtension extends Known(Suffix.unsafe(10), true)
    case object InternalServerError extends Known(Suffix.unsafe(11), true)
    case object ServiceRestart extends Known(Suffix.unsafe(12), true)
    case object TryAgainLater extends Known(Suffix.unsafe(13), true)
    case object BadGateway extends Known(Suffix.unsafe(14), true)
    case object TlsHandshake extends Known(Suffix.unsafe(15), false)

    /** A 1xxx code the protocol has not assigned (1004, 1016–1999). */
    final case class Other private[WebSocketCloseStatus] (suffix: Suffix) extends Protocol1xxx {
      override def sendable: Boolean = true
    }

  }

  // =====| 2000–2999 : reserved |=====

  final case class Reserved2xxx private[WebSocketCloseStatus] (suffix: Suffix) extends WebSocketCloseStatus {
    override val category: Category = Category.`2xxx`
    override def sendable: Boolean = true
  }

  // =====| 3000–3999 : registered (libraries / frameworks / applications) |=====

  final case class Registered3xxx private[WebSocketCloseStatus] (suffix: Suffix) extends WebSocketCloseStatus {
    override val category: Category = Category.`3xxx`
    override def sendable: Boolean = true
  }

  // =====| 4000–4999 : private use |=====

  final case class Private4xxx private[WebSocketCloseStatus] (suffix: Suffix) extends WebSocketCloseStatus {
    override val category: Category = Category.`4xxx`
    override def sendable: Boolean = true
  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Construction
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /** Total: a [[Pair]] is already a valid code. Resolves 1xxx to `Known` where assigned. */
  def fromPair(pair: Pair): WebSocketCloseStatus =
    pair.category match
      case Category.`1xxx` => Protocol1xxx.Known.fromSuffix(pair.suffix).getOrElse(Protocol1xxx.Other(pair.suffix))
      case Category.`2xxx` => Reserved2xxx(pair.suffix)
      case Category.`3xxx` => Registered3xxx(pair.suffix)
      case Category.`4xxx` => Private4xxx(pair.suffix)

  /** Runtime-validated (a code off the wire). */
  def fromCode(code: Int): Option[WebSocketCloseStatus] =
    Pair.option(code).map(fromPair)

  /** Compile-time-validated literal: `WebSocketCloseStatus(4002)` is a compile error for an out-of-range code. */
  inline def apply(inline code: Int): WebSocketCloseStatus =
    fromPair(Pair(code))

}
