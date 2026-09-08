package oxygen.mcp.domain

import oxygen.mcp.domain.model.*
import oxygen.schema.{JsonSchema, PlainTextSchema}
import zio.*

/**
  * The result codec of a derived MCP tool — the [[oxygen.mcp.generic.McpDerive]] analog of oxygen-http's
  * `ResponseCodec`. A tool's success value `A` becomes an [[McpToolResult]]; a typed error `E` becomes a
  * [[Result]] (an [[McpToolResult]] *or* an [[McpError]]):
  *
  *   - [[Success]] — encode `A` into a successful result (`isError = false`).
  *   - [[Failure]] — map a consumer error `E`. The **default** renders `E` as a *successful* result with
  *     `isError = true` (per MCP SEP-1303) so the model sees it and self-corrects; a consumer can override
  *     it to instead force `E` into a protocol/special [[McpError]] (e.g. an auth error ->
  *     [[McpError.Unauthorized]] -> `401`) by returning an `McpError` from `encode`.
  *
  * The default `Success`/`Failure` reuse a value's `JsonSchema`: the json becomes a human-readable `text`
  * content block, and (for an object) is mirrored into `structuredContent`. A `given Failure[Nothing]`
  * covers a tool that cannot fail typed-ly (`URIO[Scope, A]`), mirroring `ResponseCodec`'s `given nothing`.
  */
object McpToolResponseSchema {

  type Result = McpToolResult | McpError

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Success
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /** Encode a tool's success value into a (non-error) [[McpToolResult]]. */
  trait Success[A] {
    def encode(value: A): McpToolResponseSchema.Result
  }
  object Success extends SuccessLowPriority.LowPriority1 {

    inline def apply[A: McpToolResponseSchema.Success as inst]: McpToolResponseSchema.Success[A] = inst

    /////// Givens ///////////////////////////////////////////////////////////////

    given fromJsonSchema: [E: JsonSchema as schema] => McpToolResponseSchema.Success[E] = McpToolResponseSchema.Success.FromJsonSchema(schema)

    /////// Instances ///////////////////////////////////////////////////////////////

    final case class FromJsonSchema[A](schema: JsonSchema[A]) extends McpToolResponseSchema.Success[A] {
      override def encode(value: A): McpToolResponseSchema.Result =
        McpToolResult.json(schema.jsonEncoder.encodeJsonAST(value), false)
    }

    final case class FromPlainTextSchema[A](schema: PlainTextSchema[A]) extends McpToolResponseSchema.Success[A] {
      override def encode(value: A): McpToolResponseSchema.Result =
        McpToolResult.text(schema.encode(value), false)
    }

  }

  /////// LowPriority ///////////////////////////////////////////////////////////////

  object SuccessLowPriority {

    trait LowPriority1 {

      given fromPlainTextSchema: [E: PlainTextSchema as schema] => McpToolResponseSchema.Success[E] = McpToolResponseSchema.Success.FromPlainTextSchema(schema)

    }

  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Failure
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /** Map a tool's typed error into a [[Result]] — the default is an `isError` result; a consumer can override to an [[McpError]]. */
  trait Failure[E] {
    def encode(value: E): McpToolResponseSchema.Result
  }
  object Failure extends FailureLowPriority.LowPriority1 {

    inline def apply[A: McpToolResponseSchema.Failure as inst]: McpToolResponseSchema.Failure[A] = inst

    /////// Givens ///////////////////////////////////////////////////////////////

    given nothing: McpToolResponseSchema.Failure[Nothing] = FromNothing

    given fromJsonSchema: [E: JsonSchema as schema] => McpToolResponseSchema.Failure[E] = McpToolResponseSchema.Failure.FromJsonSchema(schema)

    /////// Instances ///////////////////////////////////////////////////////////////

    final case class FromJsonSchema[E](schema: JsonSchema[E]) extends McpToolResponseSchema.Failure[E] {
      override def encode(value: E): McpToolResponseSchema.Result =
        McpToolResult.json(schema.jsonEncoder.encodeJsonAST(value), true)
    }

    final case class FromPlainTextSchema[E](schema: PlainTextSchema[E]) extends McpToolResponseSchema.Failure[E] {
      override def encode(value: E): McpToolResponseSchema.Result =
        McpToolResult.text(schema.encode(value), true)
    }

    case object FromNothing extends McpToolResponseSchema.Failure[Nothing] {
      override def encode(value: Nothing): McpToolResponseSchema.Result = McpError.InternalError(Some("unreachable: tool has no typed error"))
    }

  }

  /////// LowPriority ///////////////////////////////////////////////////////////////

  object FailureLowPriority {

    trait LowPriority1 {

      given fromPlainTextSchema: [E: PlainTextSchema as schema] => McpToolResponseSchema.Failure[E] = McpToolResponseSchema.Failure.FromPlainTextSchema(schema)

    }

  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Helpers
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /**
    * Run a derived tool's effect into an [[McpToolResult]] — a typed failure `E` becomes a [[Result]] via
    * [[Failure]] (an `isError` result by default, or a protocol [[McpError]] if the consumer's `Failure`
    * maps it to one); a defect is left untouched so it hits the dispatcher's single defect boundary
    * ([[McpServer]]); a success becomes a result via [[Success]]. Emitted by [[oxygen.mcp.generic.McpDerive]].
    */
  def run[R, E, A](
      effect: ZIO[R, E, A],
      success: McpToolResponseSchema.Success[A],
      failure: McpToolResponseSchema.Failure[E],
  ): ZIO[R, McpError, McpToolResult] =
    effect.foldCauseZIO(
      cause =>
        cause.failureOption match {
          case Some(e) => split(failure.encode(e))
          case None    => ZIO.refailCause { cause.stripFailures } // a pure defect/interrupt — hand it to the dispatcher's single defect boundary
        },
      a => split(success.encode(a)),
    )

  private def split(result: McpToolResponseSchema.Result): IO[McpError, McpToolResult] = result match
    case result: McpToolResult => ZIO.succeed { result }
    case result: McpError      => ZIO.fail { result }

}
