package oxygen.mcp.domain.model

import oxygen.mcp.api.model.*
import oxygen.mcp.api.model.request.*
import oxygen.mcp.api.model as API
import oxygen.mcp.typeclass.*

/** The typed `server/discover` request — the stateless init handshake; its params carry only `_meta`. */
final case class ServerDiscoverRequest(
    version: JsonRpcVersion,
    id: RequestId,
    _meta: API.request.RequestMeta,
)
object ServerDiscoverRequest {

  given McpRequestCodec[ServerDiscoverRequest] =
    new McpRequestCodec[ServerDiscoverRequest] {
      override val method: McpMethod = McpMethod.ServerDiscover
      override def decode(raw: RootServerRequest, principal: Option[McpPrincipal]): Either[McpError, ServerDiscoverRequest] =
        for {
          id <- raw.id.toRight { McpError.InvalidRequest("Missing required `id` field") }
          _meta <- raw._meta.toRight { McpError.InvalidRequest("Missing required `_meta` field") }
        } yield ServerDiscoverRequest(raw.version, id, _meta)
    }

}

/** The typed `server/discover` result — the correlated request `id` + the discover payload. */
final case class ServerDiscoverResult(
    id: RequestId,
    response: API.response.ServerDiscoverResponse,
)
object ServerDiscoverResult {
  given McpResponseCodec[ServerDiscoverResult] =
    McpResponseCodec.forResult[ServerDiscoverResult, API.response.ServerDiscoverResponse](_.id, _.response)
}
