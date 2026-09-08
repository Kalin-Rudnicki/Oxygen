package oxygen.mcp.api.model.request

import oxygen.json.*
import oxygen.mcp.api.model.*
import oxygen.mcp.api.model.request.*
import oxygen.mcp.conversion.util.*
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

  /**
    * Decode the JSON-RPC request envelope. A `Left` is a structural failure (the json isn't the expected
    * shape) reported as a plain message — the dispatcher lifts it into an `InvalidRequest` protocol error.
    */
  def fromJson(json: Json): Either[String, RootServerRequest] =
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
