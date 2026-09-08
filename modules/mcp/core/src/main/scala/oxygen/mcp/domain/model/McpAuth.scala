package oxygen.mcp.domain.model

import oxygen.core.ConversionUtils

opaque type McpAuth[+A] = A
object McpAuth {
  def apply[A](value: A): McpAuth[A] = value
  extension [A](self: McpAuth[A]) def unwrap: A = self
  given [A] => Conversion[A, McpAuth[A]] = ConversionUtils.id
}
