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

  /** Render a dispatch outcome into the JSON-RPC `2.0` response envelope for request `id`. */
  def renderResponse(id: API.RequestId, outcome: Either[McpError, API.response.ServerResult]): API.response.RootServerResponse =
    outcome match
      case Right(sr) => renderResponse(id, sr)
      case Left(e)   => renderResponse(id, e)

  def renderResponse(id: API.RequestId, sr: API.response.ServerResult): API.response.SuccessResponse =
    API.response.SuccessResponse(API.JsonRpcVersion.V2, id, sr)

  def renderResponse(id: API.RequestId, e: McpError): API.response.ErrorResponse =
    API.response.ErrorResponse(API.JsonRpcVersion.V2, id, API.response.JsonRpcError(e.code.code, e.message, e.data))

  /** Encode a response envelope to its JSON AST. */
  def encodeResponse(response: API.response.RootServerResponse): Json =
    JsonSchema[API.response.RootServerResponse].jsonEncoder.encodeJsonAST(response)

}
