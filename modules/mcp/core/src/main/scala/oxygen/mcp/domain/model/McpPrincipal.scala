package oxygen.mcp.domain.model

import oxygen.schema.PlainTextSchema

opaque type McpPrincipal = String
object McpPrincipal {

  extension (self: McpPrincipal)
    def unwrap: String = self
    def encode: String = s"Bearer $self"

  def decodeOption(value: String): Option[McpPrincipal] = Option.when(value.startsWith("Bearer "))(value.stripPrefix("Bearer "))
  def decodeEither(value: String): Either[String, McpPrincipal] = decodeOption(value).toRight("Invalid MCP Bearer Principle")

  given plainTextSchema: PlainTextSchema[McpPrincipal] =
    PlainTextSchema.string.transformOrFail[McpPrincipal](decodeEither, _.encode)

}
