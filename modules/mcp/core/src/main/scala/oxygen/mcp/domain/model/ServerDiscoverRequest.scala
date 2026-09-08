package oxygen.mcp.domain.model

import oxygen.mcp.api.model.*
import oxygen.mcp.api.model.request.*
import oxygen.mcp.api.model as API
import oxygen.mcp.typeclass.*
import oxygen.predef.core.*

/** The typed `server/discover` request — the stateless init handshake; its params carry only `_meta`. */
final case class ServerDiscoverRequest(
    version: JsonRpcVersion,
    id: RequestId,
    _meta: API.request.RequestMeta,
)
object ServerDiscoverRequest {

  given McpRequestCodec[ServerDiscoverRequest] =
    new McpRequestCodec[ServerDiscoverRequest] {
      override val method: String = McpMethod.ServerDiscover.method
      override def decode(raw: RootServerRequest, principal: Option[McpPrincipal]): Either[McpError, ServerDiscoverRequest] =
        for {
          id <- raw.id.toRight { McpError.InvalidRequest("Missing required `id` field") }
          _meta <- raw._meta.toRight { McpError.InvalidRequest("Missing required `_meta` field") }
        } yield ServerDiscoverRequest(raw.version, id, _meta)
      override def encode(value: ServerDiscoverRequest): (RootServerRequest, Option[McpPrincipal]) =
        (RootServerRequest(value.version, value.id.some, method, value._meta.some, None), None)
    }

}

/** The typed `server/discover` result — the correlated request `id` + the discover payload. */
final case class ServerDiscoverResult(
    id: RequestId,
    response: API.response.ServerDiscoverResponse,
)
object ServerDiscoverResult {
  given McpResponseCodec[ServerDiscoverResult] =
    McpResponseCodec.forResult[ServerDiscoverResult, API.response.ServerDiscoverResponse](_.id, _.response)(ServerDiscoverResult(_, _))
}
