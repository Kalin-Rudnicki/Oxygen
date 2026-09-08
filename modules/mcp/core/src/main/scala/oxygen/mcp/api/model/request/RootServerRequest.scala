package oxygen.mcp.api.model.request

import oxygen.json.*
import oxygen.json.syntax.build.*
import oxygen.mcp.api.model.*
import oxygen.mcp.api.model.request.*
import oxygen.mcp.conversion.util.*
import oxygen.mcp.domain.model.McpError
import oxygen.predef.core.*
import oxygen.schema.instances.given

final case class RootServerRequest(
    version: JsonRpcVersion,
    id: Option[RequestId],
    method: String,
    _meta: Option[RequestMeta],
    params: Option[Json.Obj],
)
object RootServerRequest {

  def toJson(request: RootServerRequest): Json.Obj =
    Json.Obj.empty
      .addFieldEncoded("jsonrpc", request.version)
      .addOptionalFieldEncoded("id", request.id)
      .addFieldEncoded("method", request.method)
      .addFieldOptional("params") {
        (request.params, request._meta) match {
          case (Some(params), Some(_meta)) => params.addFieldEncoded("_meta", _meta).some
          case (Some(params), None)        => params.some
          case (None, Some(_meta))         => Json.Obj.empty.addFieldEncoded("_meta", _meta).some
          case (None, None)                => None
        }
      }

  def fromJson(json: Json): Either[McpError, RootServerRequest] =
    for {
      json <- json.jsonObjectOrFail
      version <- json.decodeRequired[JsonRpcVersion]("jsonrpc")
      id <- json.decodeOptional[RequestId]("id")
      method <- json.decodeRequired[String]("method")
      params <- json.decodeOptional[Json.Obj]("params")
      _meta <- params.traverse(_.decodeOptional[RequestMeta]("_meta"))
    } yield RootServerRequest(
      version = version,
      id = id,
      method = method,
      _meta = _meta.flatten,
      params = params,
    )

}
