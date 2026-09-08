package oxygen.mcp.typeclass

import oxygen.json.*
import oxygen.mcp.api.model.response.ToolInputSchema
import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import oxygen.predef.core.*
import zio.*

/**
  * The full (named / positional) codec for a single parameter of a derived MCP tool — the
  * [[oxygen.mcp.generic.McpDerive]] analog of oxygen-http's applied `RequestCodec.PathLike` (the codec you
  * get once a name has been paired with a name-agnostic partial). A parameter is either:
  *
  *   - model-supplied — a named [[Field]], produced by [[McpFieldParamCodec.named]]: it decodes from the
  *     `tools/call` `arguments` and contributes an [[inputParam]] to the tool's `inputSchema`; or
  *   - injected — supplied from the [[McpToolInput]] rather than the arguments, and excluded from the
  *     input schema (`inputParam = None`): the authenticated caller as any type with a
  *     [[McpPrincipalDecoder]] ([[principal]] / [[optionalPrincipal]]), or the whole [[toolInput]].
  */
sealed trait McpParamCodec[A] {

  def paramName: String

  /** The parameter's contribution to the tool's `inputSchema`, or `None` when injected (not decoded). */
  def inputParam: Option[API.response.ToolInputSchema.Param]

  /** Decode this parameter from the call `arguments` and/or the surrounding [[McpToolInput]]. */
  def decode(args: Json, input: McpToolInput): Either[McpError, A]

  def authType: ToolAuthType

  final def map[B](ab: A => B): McpParamCodec[B] = McpParamCodec.Mapped(this, ab)
  final def mapOrFail[B](ab: A => Either[McpError, B]): McpParamCodec[B] = McpParamCodec.MappedOrFail(this, ab)

  final def mapOrFailOption[B](ab: A => Option[B]): McpParamCodec[B] = this.mapOrFail(ab(_).toRight(McpError.InvalidParams(paramName, "Unable to decode field")))
  final def mapOrFailMessage[B](ab: A => Either[String, B]): McpParamCodec[B] = this.mapOrFail(ab(_).leftMap(McpError.InvalidParams(paramName, _)))

}
object McpParamCodec extends McpParamCodecLowPriority.LowPriority1 {

  inline def apply[A: McpParamCodec as inst]: McpParamCodec[A] = inst

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Givens
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /** The whole [[McpToolInput]], injected for handlers that need the raw call context. */
  given mcpToolInput: McpParamCodec[McpToolInput] = McpToolInputCodec

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Instances
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /** A model-supplied parameter: a name-agnostic [[McpFieldParamCodec]] paired with a name (+ `@mcpDoc`). */
  final case class Field[A](name: String, doc: Option[String], field: McpFieldParamCodec[A]) extends McpParamCodec[A] {
    override def paramName: String = name
    override def authType: ToolAuthType = field.authType
    override val inputParam: Option[API.response.ToolInputSchema.Param] =
      Some(API.response.ToolInputSchema.Param(name, field.schema, field.required, doc))
    override def decode(args: Json, input: McpToolInput): Either[McpError, A] =
      args.requireJsonObject.flatMap { args => field.decodeField(name, args.findField(name)) }
  }

  sealed trait Special[A] extends McpParamCodec[A] {
    override final def paramName: String = "<internal>"
    override final def inputParam: Option[ToolInputSchema.Param] = None
  }

  object McpToolInputCodec extends McpParamCodec.Special[McpToolInput] {
    override def authType: ToolAuthType = ToolAuthType.OptionalAuth // not a huge fan of this... maybe split `auth` out into a separate param?
    override def decode(args: Json, input: McpToolInput): Either[McpError, McpToolInput] = input.asRight
  }

  final case class RequiredPrincipal[A](decoder: McpPrincipalDecoder[A]) extends McpParamCodec.Special[A] {
    override def authType: ToolAuthType = ToolAuthType.RequiredAuth
    override def decode(args: Json, input: McpToolInput): Either[McpError, A] =
      input.principal.toRight(McpError.Unauthorized("authentication required")).flatMap(decoder.decode)
  }

  final case class OptionalPrincipal[A](decoder: McpPrincipalDecoder[A]) extends McpParamCodec.Special[Option[A]] {
    override def authType: ToolAuthType = ToolAuthType.OptionalAuth
    override def decode(args: Json, input: McpToolInput): Either[McpError, Option[A]] =
      input.principal.traverse(decoder.decode)
  }

  sealed trait Transformed[A] extends McpParamCodec[A]

  final case class Mapped[A, B](a: McpParamCodec[A], ab: A => B) extends McpParamCodec.Transformed[B] {
    override def paramName: String = a.paramName
    override def inputParam: Option[ToolInputSchema.Param] = a.inputParam
    override def authType: ToolAuthType = a.authType
    override def decode(args: Json, input: McpToolInput): Either[McpError, B] = a.decode(args, input).map(ab)
  }

  final case class MappedOrFail[A, B](a: McpParamCodec[A], ab: A => Either[McpError, B]) extends McpParamCodec.Transformed[B] {
    override def paramName: String = a.paramName
    override def inputParam: Option[ToolInputSchema.Param] = a.inputParam
    override def authType: ToolAuthType = a.authType
    override def decode(args: Json, input: McpToolInput): Either[McpError, B] = a.decode(args, input).flatMap(ab)
  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Helpers
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  extension (self: Json)
    private def requireJsonObject: Either[McpError, Json.Obj] = self match
      case self: Json.Obj => self.asRight
      case _              => McpError.InvalidRequest("params are not a json object").asLeft

  extension (self: Json.Obj)
    private def findField(fieldName: String): Option[Json] =
      self.value.collectFirst { case (`fieldName`, fieldValue) => fieldValue }

  /** Decode a param via its codec and continue with the value, or fail with the decode error. Emitted by [[oxygen.mcp.generic.McpDerive]]. */
  def runParam[R, A, B](codec: McpParamCodec[A], args: Json, input: McpToolInput)(use: A => ZIO[R, McpError, B]): ZIO[R, McpError, B] =
    codec.decode(args, input) match
      case Right(value) => use(value)
      case Left(error)  => ZIO.fail { error }

}

//////////////////////////////////////////////////////////////////////////////////////////////////////
//      LowPriority
//////////////////////////////////////////////////////////////////////////////////////////////////////

object McpParamCodecLowPriority {

  trait LowPriority1 extends LowPriority2 {

    given optionalPrincipal: [A: McpPrincipalDecoder as decoder] => McpParamCodec[Option[A]] = McpParamCodec.OptionalPrincipal(decoder)

  }

  trait LowPriority2 {

    given principal: [A: McpPrincipalDecoder as decoder] => McpParamCodec[A] = McpParamCodec.RequiredPrincipal(decoder)

  }

}
