package oxygen.mcp.api.model.response

import oxygen.json.*
import oxygen.mcp.api.model.{JsonRpcVersion, RequestId}
import oxygen.schema.JsonSchema

/**
  * The server -> client JSON-RPC response envelope (MCP `2026-07-28`) — the `result` XOR `error` sum.
  * JSON-RPC responses carry no `method` discriminator (the client correlates by `id`), so success and
  * failure are two distinct product shapes ([[SuccessResponse]] / [[ErrorResponse]]), not a tagged union.
  */
sealed trait RootServerResponse {
  val jsonrpc: JsonRpcVersion
  val id: RequestId
}
object RootServerResponse {

  given JsonSchema[RootServerResponse] =
    (JsonSchema[SuccessResponse] <|| JsonSchema[ErrorResponse]).transform[RootServerResponse](
      identity,
      {
        case response: ErrorResponse   => response
        case response: SuccessResponse => response
      },
    )

}

/**
  * The server -> client JSON-RPC failure response envelope (MCP `2026-07-28`). Like [[SuccessResponse]]
  * it carries no `method` discriminator — the client correlates by `id` — and pairs the request `id`
  * with the [[JsonRpcError]] describing the failure.
  */
final case class ErrorResponse(
    jsonrpc: JsonRpcVersion,
    id: RequestId,
    error: JsonRpcError,
) extends RootServerResponse derives JsonSchema

/**
  * The server -> client JSON-RPC success response envelope (MCP `2026-07-28`). JSON-RPC responses carry
  * no `method` discriminator — the client correlates by `id` — so success and failure are two distinct
  * product shapes rather than a tagged union. The method-specific result payload
  * ([[ServerDiscoverResponse]] / [[ListToolsResponse]] / [[CallToolResponse]]) is carried pre-encoded
  * as [[oxygen.json.Json]] in [[SuccessResponse.result]].
  */
final case class SuccessResponse(
    jsonrpc: JsonRpcVersion,
    id: RequestId,
    result: ServerResult,
) extends RootServerResponse derives JsonSchema
