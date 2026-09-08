package oxygen.mcp.typeclass

import oxygen.mcp.api.model.*
import oxygen.mcp.api.model as API
import oxygen.schema.JsonSchema

/**
  * The response half of a method's codec: encode a typed result `A` into the JSON-RPC success response
  * envelope ([[API.response.RootServerResponse]]). A protocol error is rendered separately, by the
  * dispatcher's error conversion — so this only ever produces a [[API.response.SuccessResponse]].
  */
trait McpResponseCodec[A] {

  def encode(value: A): API.response.RootServerResponse

}
object McpResponseCodec {

  inline def apply[A: McpResponseCodec as inst]: McpResponseCodec[A] = inst

  /**
    * Build a response codec for a typed result `R` that carries the request `id` and a `JsonSchema`-encodable
    * method payload `P` (`ServerDiscoverResponse` / `ListToolsResponse` / `CallToolResponse`).
    */
  def forResult[R, P: JsonSchema as payloadSchema](idOf: R => RequestId, payloadOf: R => P): McpResponseCodec[R] =
    new McpResponseCodec[R] {
      override def encode(value: R): API.response.RootServerResponse =
        API.response.SuccessResponse(JsonRpcVersion.V2, idOf(value), API.response.ServerResult.wrap(payloadSchema.jsonEncoder.encodeJsonAST(payloadOf(value))))
    }

}
