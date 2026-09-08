package oxygen.mcp.typeclass

import oxygen.mcp.api.model.McpMethod
import oxygen.mcp.api.model.request.*
import oxygen.mcp.domain.model.*

/** Decode a raw JSON-RPC request envelope (+ the resolved principal) into a method's typed request `A`. */
trait McpRequestCodec[A] {

  val method: McpMethod

  def decode(raw: RootServerRequest, principal: Option[McpPrincipal]): Either[McpError, A]

}
