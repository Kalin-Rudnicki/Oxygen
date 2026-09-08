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

final case class ToolsCallRequest(
    version: JsonRpcVersion,
    id: RequestId,
    _meta: API.request.RequestMeta,
    params: ToolsCallRequest.Params,
    principal: Option[McpPrincipal],
)
object ToolsCallRequest {

  final case class Params(
      name: String,
      arguments: Option[ToolArguments],
  ) derives JsonSchema

  given McpRequestCodec[ToolsCallRequest] =
    new McpRequestCodec[ToolsCallRequest] {

      override val method: String = "tools/call"

      override def decode(raw: RootServerRequest, principal: Option[McpPrincipal]): Either[McpError, ToolsCallRequest] =
        for {
          id <- raw.id.toRight { McpError.InvalidRequest("Missing required `id` field") }
          _meta <- raw._meta.toRight { McpError.InvalidRequest("Missing required `_meta` field") }
          params <- raw.params.toRight { McpError.InvalidRequest("Missing required `params` field") }
          params <- params.fromJsonAST[Params].leftMap(e => McpError.InvalidRequest(s"Unable to parse `params` : ${e.getMessage}"))
        } yield ToolsCallRequest(
          version = raw.version,
          id = id,
          _meta = _meta,
          params = params,
          principal = principal,
        )

      override def encode(value: ToolsCallRequest): (RootServerRequest, Option[McpPrincipal]) =
        (
          RootServerRequest(
            version = value.version,
            id = value.id.some,
            method = method,
            _meta = value._meta.some,
            params = value.params.toJsonAST.some.collect { case j: Json.Obj => j },
          ),
          value.principal,
        )

    }

}

/** The typed `tools/call` result — the correlated request `id` + the call payload. */
final case class ToolsCallResult(
    id: RequestId,
    response: API.response.CallToolResponse,
)
object ToolsCallResult {
  given McpResponseCodec[ToolsCallResult] =
    McpResponseCodec.forResult[ToolsCallResult, API.response.CallToolResponse](_.id, _.response)(ToolsCallResult(_, _))
}
