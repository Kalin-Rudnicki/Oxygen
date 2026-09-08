package oxygen.mcp.domain

import oxygen.json.Json
import oxygen.mcp.domain.model.*
import oxygen.mcp.typeclass.McpParamCodec
import oxygen.schema.{JsonSchema, PlainTextSchema}
import zio.*

/**
  * The result codec of a derived MCP tool — the [[oxygen.mcp.generic.McpDerive]] analog of oxygen-http's
  * `ResponseCodec`. A tool's success value `A` becomes an [[McpToolResult]]; a typed error `E` is forced
  * into a protocol [[McpError]]:
  *
  *   - [[Success]] — encode `A` into a successful result (`isError = false`).
  *   - [[Failure]] — map an arbitrary consumer error `E` into an [[McpError]] (the protocol error), which
  *     the HTTP layer surfaces (e.g. an auth error -> [[McpError.Unauthorized]] -> `401` + `WWW-Authenticate`).
  *
  * The default `Success` reuses a value's `JsonSchema`: the json becomes a human-readable `text` content
  * block, and (for an object) is mirrored into `structuredContent`. The default `Failure` maps `E` to a
  * generic [[McpError.InternalError]] carrying the compact-encoded value — a consumer overrides it (for
  * auth/etc.) to return [[McpError.Unauthorized]] / [[McpError.Forbidden]] / [[McpError.InvalidParams]] / …
  * A `given Failure[Nothing]` covers a tool that cannot fail typed-ly (`URIO[Scope, A]`), mirroring
  * `ResponseCodec`'s `given nothing`.
  */
object McpToolResponseSchema {

  type Result = McpToolResult | McpError

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Success
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /** Encode a tool's success value into a (non-error) [[McpToolResult]]. */
  trait Success[A] {
    def encode(config: McpServerConfig, value: A): McpToolResponseSchema.Result
  }
  object Success extends SuccessLowPriority.LowPriority1 {

    inline def apply[A: McpToolResponseSchema.Success as inst]: McpToolResponseSchema.Success[A] = inst

    /////// Givens ///////////////////////////////////////////////////////////////

    given fromJsonSchema: [E: JsonSchema as schema] => McpToolResponseSchema.Success[E] = McpToolResponseSchema.Success.FromJsonSchema(schema)

    /////// Instances ///////////////////////////////////////////////////////////////

    final case class FromJsonSchema[A](schema: JsonSchema[A]) extends McpToolResponseSchema.Success[A] {
      override def encode(config: McpServerConfig, value: A): McpToolResponseSchema.Result =
        McpToolResult.json(schema.jsonEncoder.encodeJsonAST(value), false)
    }

    final case class FromPlainTextSchema[A](schema: PlainTextSchema[A]) extends McpToolResponseSchema.Success[A] {
      override def encode(config: McpServerConfig, value: A): McpToolResponseSchema.Result =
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

  /** Map a tool's typed error into the protocol [[McpError]] that surfaces at the transport. */
  trait Failure[E] {
    def encode(config: McpServerConfig, value: E): McpToolResponseSchema.Result
  }
  object Failure extends FailureLowPriority.LowPriority1 {

    inline def apply[A: McpToolResponseSchema.Failure as inst]: McpToolResponseSchema.Failure[A] = inst

    /////// Givens ///////////////////////////////////////////////////////////////

    given nothing: McpToolResponseSchema.Failure[Nothing] = FromNothing

    given fromJsonSchema: [E: JsonSchema as schema] => McpToolResponseSchema.Failure[E] = McpToolResponseSchema.Failure.FromJsonSchema(schema)

    /////// Instances ///////////////////////////////////////////////////////////////

    final case class FromJsonSchema[E](schema: JsonSchema[E]) extends McpToolResponseSchema.Failure[E] {
      override def encode(config: McpServerConfig, value: E): McpToolResponseSchema.Result =
        McpToolResult.json(schema.jsonEncoder.encodeJsonAST(value), true)
    }

    final case class FromPlainTextSchema[E](schema: PlainTextSchema[E]) extends McpToolResponseSchema.Failure[E] {
      override def encode(config: McpServerConfig, value: E): McpToolResponseSchema.Result =
        McpToolResult.text(schema.encode(value), true)
    }

    case object FromNothing extends McpToolResponseSchema.Failure[Nothing] {
      override def encode(config: McpServerConfig, value: Nothing): McpToolResponseSchema.Result = McpError.InternalError(Some("unreachable: tool has no typed error"))
    }

    final case class ExtractPartialError[E](a: McpToolResponseSchema.Failure[E], partial: (McpServerConfig, E) => Option[McpError]) extends McpToolResponseSchema.Failure[E] {
      override def encode(config: McpServerConfig, value: E): McpToolResponseSchema.Result =
        partial(config, value).getOrElse { a.encode(config, value) }
    }

    final case class Contramapped[A, B](a: McpToolResponseSchema.Failure[A], ba: B => A) extends McpToolResponseSchema.Failure[B] {
      override def encode(config: McpServerConfig, value: B): McpToolResponseSchema.Result = a.encode(config, ba(value))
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
    * Run a derived tool's effect into an [[McpToolResult]] — a typed failure `E` becomes a protocol
    * [[McpError]] via [[Failure]] (which then surfaces at the HTTP layer); a defect is caught (never dies)
    * and reported as an [[McpError.InternalError]]; a success becomes a result via [[Success]]. Emitted by
    * [[oxygen.mcp.generic.McpDerive]].
    */
  def run[R, E, A](
      effect: ZIO[R, E, A],
      success: McpToolResponseSchema.Success[A],
      failure: McpToolResponseSchema.Failure[E],
      config: McpServerConfig,
  ): ZIO[R, McpError, McpToolResult] =
    effect.foldCauseZIO(
      cause =>
        cause.failureOption match {
          case Some(e) => split(failure.encode(config, e))
          case None    => ZIO.fail { defectError(cause) }
        },
      a => split(success.encode(config, a)),
    )

  // FIX-PRE-MERGE (KR) : move
  def runParam[R, A, B](
      codec: McpParamCodec[A],
      args: Json,
      input: McpToolInput,
  )(
      use: A => ZIO[R, McpError, B],
  ): ZIO[R, McpError, B] =
    codec.decode(args, input) match
      case Right(value) => use(value)
      case Left(error)  => ZIO.fail { error }

  private def defectError(cause: Cause[Any]): McpError =
    McpError.InternalError(Some(cause.failureOrCause.fold(_.toString, _.prettyPrint)))

  private def split(result: McpToolResponseSchema.Result): IO[McpError, McpToolResult] = result match
    case result: McpToolResult => ZIO.succeed { result }
    case result: McpError      => ZIO.fail { result }

}
