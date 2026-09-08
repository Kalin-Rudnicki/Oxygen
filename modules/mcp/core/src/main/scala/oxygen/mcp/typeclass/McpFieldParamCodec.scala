package oxygen.mcp.typeclass

import oxygen.json.*
import oxygen.mcp.domain.model.*
import oxygen.predef.core.*
import oxygen.schema.{JsonSchema, PlainTextSchema}

/**
  * The name-agnostic half of a derived MCP tool's per-parameter codec — the [[oxygen.mcp.generic.McpDerive]]
  * analog of oxygen-http's `PartialPathCodec` (the "partial", un-named codec you then apply a name to,
  * yielding a `RequestCodec.PathLike`). A field codec knows how to describe a single JSON field of type
  * `A` (its [[schema]] + [[required]]-ness) and how to [[decodeField decode]] a `Json` value into `A`, but
  * carries no parameter name; [[named]] pairs it with a name (+ `@mcpDoc`) to produce a full
  * [[McpParamCodec]] (an [[McpParamCodec.Field]]).
  */
sealed trait McpFieldParamCodec[A] {

  /** The JSON schema describing this field's value type — its contribution to the tool's `inputSchema`. */
  def schema: JsonSchema[A]

  def decodeProvidedField(fieldName: String, fieldValue: Json): Either[McpError, A]

  val onMissingFromObject: Option[A]

  def authType: ToolAuthType

  /** Whether this field is required in the tool's `inputSchema` (`false` for an `Option` field). */
  final def required: Boolean = onMissingFromObject.isEmpty

  final def decodeField(fieldName: String, fieldValue: Option[Json]): Either[McpError, A] = fieldValue match
    case Some(fieldValue) => decodeProvidedField(fieldName, fieldValue)
    case None             => onMissingFromObject.toRight(McpError.InvalidParams(fieldName, s"Missing required field '$fieldName'"))

  /** Pair this field codec with a parameter name (+ `@mcpDoc`), producing the full named [[McpParamCodec]]. */
  final def named(name: String, doc: Option[String] = None): McpParamCodec[A] =
    McpParamCodec.Field(name, doc, this)

}
object McpFieldParamCodec extends McpFieldParamCodecLowPriority.LowPriority1 {

  inline def apply[A: McpFieldParamCodec as inst]: McpFieldParamCodec[A] = inst

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Givens
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  given optional: [A: McpFieldParamCodec as codec] => McpFieldParamCodec[Option[A]] = McpFieldParamCodec.Optional(codec)

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Instances
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  sealed trait Special[A] extends McpFieldParamCodec[A]

  /** A field codec backed by a `JsonSchema[A]` — the value is decoded straight from its JSON AST. */
  final case class JsonField[A](schema: JsonSchema[A]) extends McpFieldParamCodec.Special[A] {
    override val onMissingFromObject: Option[A] = schema.jsonDecoder.onMissingFromObject
    override def authType: ToolAuthType = ToolAuthType.NoAuth
    override def decodeProvidedField(fieldName: String, fieldValue: Json): Either[McpError, A] =
      schema.jsonDecoder.decodeJsonAST(fieldValue).leftMap { e => McpError.InvalidParams(fieldName, e.getMessage) }
  }

  final case class Optional[A](a: McpFieldParamCodec[A]) extends McpFieldParamCodec.Special[Option[A]] {
    override val schema: JsonSchema[Option[A]] = JsonSchema.option(using a.schema)
    override val onMissingFromObject: Option[Option[A]] = None.some
    override def authType: ToolAuthType = a.authType.optionalAuth
    override def decodeProvidedField(fieldName: String, fieldValue: Json): Either[McpError, Option[A]] = a.decodeProvidedField(fieldName, fieldValue).map(_.some)

  }

}

//////////////////////////////////////////////////////////////////////////////////////////////////////
//      LowPriority
//////////////////////////////////////////////////////////////////////////////////////////////////////

object McpFieldParamCodecLowPriority {

  trait LowPriority1 extends LowPriority2 {

    /** The default field codec for any `A` with a `JsonSchema` — what [[oxygen.mcp.generic.McpDerive]] summons. */
    given fromJsonSchema: [A: JsonSchema as schema] => McpFieldParamCodec[A] = McpFieldParamCodec.JsonField(schema)

  }

  trait LowPriority2 {

    /** The default field codec for any `A` with a `JsonSchema` — what [[oxygen.mcp.generic.McpDerive]] summons. */
    given fromPlainTextSchema: [A: PlainTextSchema as schema] => McpFieldParamCodec[A] = McpFieldParamCodec.fromJsonSchema(using JsonSchema.fromPlainText[A])

  }

}
