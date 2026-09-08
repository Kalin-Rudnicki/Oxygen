package oxygen.mcp.typeclass

import oxygen.mcp.api.model.request.*
import oxygen.mcp.domain.model.*

/**
  * Decode a raw JSON-RPC request envelope (+ the resolved principal) into a method's typed request `A`.
  * The wire [[method]] is a plain `String` (not the [[oxygen.mcp.api.model.McpMethod]] enum) so a consumer
  * can register a handler for a method outside the built-in surface.
  */
trait McpRequestCodec[A] {

  val method: String

  def decode(raw: RootServerRequest, principal: Option[McpPrincipal]): Either[McpError, A]

}
