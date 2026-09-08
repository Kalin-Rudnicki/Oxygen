package oxygen.mcp.typeclass

import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*

trait McpResponseCodec[A] {

  def encode(value: A): API.response.RootServerResponse

  def decode(value: API.response.RootServerResponse): Either[McpError, A]

}
