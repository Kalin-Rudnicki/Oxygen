package oxygen.mcp.domain

import oxygen.json.*
import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import oxygen.schema.JsonSchema

/**
  * The wire boundary between a dispatch outcome and the JSON-RPC `2.0` response envelope
  * ([[API.response.RootServerResponse]]) — pure and transport-neutral (no HTTP).
  */
object McpCodec {

  /** Render a domain [[McpError]] into a JSON-RPC `2.0` error response envelope for request `id`. */
  def renderResponse(id: API.RequestId, e: McpError): API.response.ErrorResponse =
    API.response.ErrorResponse(API.JsonRpcVersion.V2, id, API.response.JsonRpcError(e.code.code, e.message, e.data))

  /** Encode a response envelope to its JSON AST. */
  def encodeResponse(response: API.response.RootServerResponse): Json =
    JsonSchema[API.response.RootServerResponse].jsonEncoder.encodeJsonAST(response)

}
