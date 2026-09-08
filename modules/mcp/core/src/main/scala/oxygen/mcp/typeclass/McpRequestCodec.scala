package oxygen.mcp.typeclass

import oxygen.mcp.api.model.request.*
import oxygen.mcp.domain.model.*

trait McpRequestCodec[A] {

  val method: String

  def decode(raw: RootServerRequest, bearer: Option[McpPrincipal]): Either[McpError, A]

  def encode(value: A): (RootServerRequest, Option[McpPrincipal])

}
