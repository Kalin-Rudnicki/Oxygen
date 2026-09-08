package oxygen.mcp.typeclass

import oxygen.mcp.api.model.*
import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import oxygen.predef.core.*
import oxygen.schema.JsonSchema

/**
  * The response half of a method's codec: turn a typed result `A` into the JSON-RPC response envelope
  * ([[API.response.RootServerResponse]]) and back. `encode` always yields a [[API.response.SuccessResponse]]
  * (a protocol error is rendered separately, by the dispatcher's error conversion); `decode` is the
  * client-side inverse (an [[API.response.ErrorResponse]] can't produce a success result).
  */
trait McpResponseCodec[A] {

  def encode(value: A): API.response.RootServerResponse

  def decode(value: API.response.RootServerResponse): Either[McpError, A]

}
object McpResponseCodec {

  inline def apply[A: McpResponseCodec as inst]: McpResponseCodec[A] = inst

  /**
    * Build a response codec for a typed result `R` that carries the request `id` and a `JsonSchema`-encodable
    * method payload `P` (`ServerDiscoverResponse` / `ListToolsResponse` / `CallToolResponse`).
    */
  def forResult[R, P: JsonSchema as payloadSchema](idOf: R => RequestId, payloadOf: R => P)(mk: (RequestId, P) => R): McpResponseCodec[R] =
    new McpResponseCodec[R] {
      override def encode(value: R): API.response.RootServerResponse =
        API.response.SuccessResponse(JsonRpcVersion.V2, idOf(value), API.response.ServerResult.wrap(payloadSchema.jsonEncoder.encodeJsonAST(payloadOf(value))))
      override def decode(value: API.response.RootServerResponse): Either[McpError, R] =
        value match
          case success: API.response.SuccessResponse =>
            payloadSchema.jsonDecoder.decodeJsonAST(success.result.unwrap).bimap(e => McpError.ParseError(e.getMessage), p => mk(success.id, p))
          case error: API.response.ErrorResponse =>
            McpError.InternalError(s"expected a success response, got error: ${error.error.message}".some).asLeft
    }

}
