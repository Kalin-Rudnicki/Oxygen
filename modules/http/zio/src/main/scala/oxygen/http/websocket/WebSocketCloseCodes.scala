package oxygen.http.websocket

import oxygen.core.TypeTag
import oxygen.http.core.wsStatusCode
import oxygen.meta.{given, *}
import oxygen.meta.k0.*
import oxygen.quoted.*
import scala.quoted.*

/**
  * Which websocket close code(s) an error type is sent as — the twin of `StatusCodes[A]` for HTTP statuses.
  * Derived from `@wsStatusCode` on the type (one exact code) or on each case of a flat sum (one code per case).
  */
trait WebSocketCloseCodes[E] {

  /** Every code this type can be sent as; how a receiver tells "one of ours" from a foreign close. */
  val expected: Set[WebSocketCloseStatus]

  /** For sum-typed errors, the code each case maps to (keyed by full type name, as `StatusCodes.CaseStatus`). Empty otherwise. */
  val caseStatuses: List[WebSocketCloseCodes.CaseStatus]

  def status(value: E): WebSocketCloseStatus

}
object WebSocketCloseCodes {

  inline def apply[E](using ev: WebSocketCloseCodes[E]): WebSocketCloseCodes[E] = ev

  final case class CaseStatus(caseName: String, status: WebSocketCloseStatus)

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Impls
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  final case class Exact[E](exact: WebSocketCloseStatus) extends WebSocketCloseCodes[E] {
    override val expected: Set[WebSocketCloseStatus] = Set(exact)
    override val caseStatuses: List[CaseStatus] = Nil
    override def status(value: E): WebSocketCloseStatus = exact
  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Generic
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /** Validate the annotation's literal at derivation time: in range, and sendable. */
  private def validated(annot: wsStatusCode, where: String)(using Quotes): WebSocketCloseStatus =
    WebSocketCloseStatus.fromCode(annot.code) match
      case Some(status) if status.sendable => status
      case Some(status)                    => report.errorAndAbort(s"@wsStatusCode(${annot.code}) on $where: $status is receive-only (1005 / 1006 / 1015) and can never be sent")
      case None                            => report.errorAndAbort(s"@wsStatusCode(${annot.code}) on $where: not a valid websocket close code (1000–4999)")

  private def statusExpr(status: WebSocketCloseStatus)(using Quotes): Expr[WebSocketCloseStatus] =
    // `Suffix` is opaque outside its companion, so its literal is rebuilt through `unsafe` — safe here: validated above
    '{ WebSocketCloseStatus.fromPair(WebSocketCloseStatus.Pair(${ Expr(status.category) }, WebSocketCloseStatus.Suffix.unsafe(${ Expr(status.suffix.unwrap) }))) }

  private def derivedImpl[E: Type](using Quotes): Expr[WebSocketCloseCodes[E]] =
    Generic.of[E](Derivable.Config(defaultUnrollStrategy = SumGeneric.UnrollStrategy.Unroll)).productOrSumGenericSelf match {
      case generic: ProductGeneric[E] =>
        val status: WebSocketCloseStatus = validated(generic.annotations.requiredOfValue[wsStatusCode], generic.label)
        '{ WebSocketCloseCodes.Exact[E](${ statusExpr(status) }) }
      case generic: SumGeneric.FlatGeneric[E] =>
        val caseStatuses: List[Expr[CaseStatus]] =
          generic.mapChildren
            .map { [b <: E] => (_, _) ?=> (kase: generic.Case[b]) =>
              val status: WebSocketCloseStatus = validated(kase.annotations.requiredOfValue[wsStatusCode], kase.name)
              '{ WebSocketCloseCodes.CaseStatus(summon[TypeTag[b]].prefixAll, ${ statusExpr(status) }) }
            }
            .to[List]

        def statusImpl(value: Expr[E]): Expr[WebSocketCloseStatus] =
          generic.matcher.instance(value) { [b <: E] => (_, _) ?=> (kase: generic.Case[b]) =>
            val status: WebSocketCloseStatus = validated(kase.annotations.requiredOfValue[wsStatusCode], kase.name)
            kase.caseExtractor.withRHS { _ => statusExpr(status) }
          }

        val caseStatusesExpr: Expr[List[CaseStatus]] = Expr.ofList(caseStatuses)

        '{
          new WebSocketCloseCodes[E] {
            override val caseStatuses: List[WebSocketCloseCodes.CaseStatus] = $caseStatusesExpr
            override val expected: Set[WebSocketCloseStatus] = caseStatuses.map(_.status).toSet
            override def status(value: E): WebSocketCloseStatus = ${ statusImpl('value) }
          }
        }
      case _: SumGeneric[E] => report.errorAndAbort("not possible... not flattened?")
    }

  inline def derived[E]: WebSocketCloseCodes[E] = ${ derivedImpl[E] }

}
