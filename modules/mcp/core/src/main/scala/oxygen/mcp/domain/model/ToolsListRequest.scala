package oxygen.mcp.domain.model

import oxygen.json.*
import oxygen.json.syntax.json.*
import oxygen.mcp.api.model.*
import oxygen.mcp.api.model.request.*
import oxygen.mcp.api.model as API
import oxygen.mcp.typeclass.*
import oxygen.predef.core.*
import oxygen.schema.JsonSchema
import oxygen.schema.instances.given

/** The typed `tools/list` request — optional pagination `cursor` + `_meta`. */
final case class ToolsListRequest(
    version: JsonRpcVersion,
    id: RequestId,
    _meta: API.request.RequestMeta,
    params: ToolsListRequest.Params,
    principal: Option[McpPrincipal],
)
object ToolsListRequest {

  final case class Params(
      cursor: Option[String],
  ) derives JsonSchema

  given McpRequestCodec[ToolsListRequest] =
    new McpRequestCodec[ToolsListRequest] {
      override val method: McpMethod = McpMethod.ToolsList
      override def decode(raw: RootServerRequest, principal: Option[McpPrincipal]): Either[McpError, ToolsListRequest] =
        for {
          id <- raw.id.toRight { McpError.InvalidRequest("Missing required `id` field") }
          _meta <- raw._meta.toRight { McpError.InvalidRequest("Missing required `_meta` field") }
          params <- raw.params.getOrElse(Json.Obj.empty).fromJsonAST[Params].leftMap(e => McpError.InvalidRequest(s"Unable to parse `params` : ${e.getMessage}"))
        } yield ToolsListRequest(raw.version, id, _meta, params, principal)
    }

}

/** The typed `tools/list` result — the correlated request `id` + the tool list payload. */
final case class ToolsListResult(
    id: RequestId,
    response: API.response.ListToolsResponse,
)
object ToolsListResult {
  given McpResponseCodec[ToolsListResult] =
    McpResponseCodec.forResult[ToolsListResult, API.response.ListToolsResponse](_.id, _.response)
}
