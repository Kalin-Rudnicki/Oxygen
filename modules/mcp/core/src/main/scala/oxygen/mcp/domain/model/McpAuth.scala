package oxygen.mcp.domain.model

/**
  * Marks a derived-tool parameter as "inject this, decoded from the bearer" (via a
  * [[oxygen.mcp.typeclass.McpPrincipalDecoder]]) rather than a model-supplied argument. Wrapping in the
  * opaque type is what keeps the auto `plainText` principal-decoder from firing for an ordinary
  * `PlainTextSchema` field type.
  */
opaque type McpAuth[+A] = A
object McpAuth {
  def apply[A](value: A): McpAuth[A] = value
  extension [A](self: McpAuth[A]) def unwrap: A = self
}
