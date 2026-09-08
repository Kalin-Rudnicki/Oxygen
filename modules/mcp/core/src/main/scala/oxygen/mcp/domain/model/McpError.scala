package oxygen.mcp.domain.model

import oxygen.json.*
import oxygen.mcp.api.model as API
import oxygen.predef.core.*
import oxygen.schema.JsonSchema

/**
  * A failure raised while dispatching a request — the domain counterpart of a JSON-RPC error. Each case
  * fixes an [[RpcErrorCode]] + human message (+ optional structured `data`). The dispatcher folds a
  * [[ProtocolKind]] error into a **successful** JSON-RPC error body (HTTP `200`); a [[SpecialKind]] error
  * (auth) is the one thing that escapes, surfaced by the HTTP layer as `401`/`403` with a
  * `WWW-Authenticate` challenge (it still carries a code/message so a non-HTTP transport can render
  * *something*).
  *
  * This is the *protocol/transport* error channel — not how a tool reports a business failure. A derived
  * tool's typed error `E` is, by default, rendered as a **successful** [[McpToolResult]] with
  * `isError = true` (per MCP SEP-1303) so the model can see it and self-correct; only a consumer's custom
  * [[McpToolResponseSchema.Failure]] turns `E` into one of these (e.g. an auth error -> [[Unauthorized]]).
  * An argument-decode failure is an [[InvalidParams]] protocol error.
  */
sealed trait McpError {

  def code: RpcErrorCode
  def message: String
  def data: Option[Json]

}
object McpError {

  /** A protocol error — folded into a successful JSON-RPC error body (HTTP `200`), echoing the request `id`. */
  sealed trait ProtocolKind extends McpError

  /** An error that escapes the JSON-RPC body — the HTTP layer surfaces it as a real `401`/`403`. */
  sealed trait SpecialKind extends McpError

  sealed trait UnauthorizedKind extends McpError.SpecialKind
  sealed trait ForbiddenKind extends McpError.SpecialKind

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Cases
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  final case class ParseError(detail: String) extends McpError.ProtocolKind {
    override val code: RpcErrorCode = RpcErrorCode.ParseError
    override val message: String = s"parse error: $detail"
    override val data: Option[Json] = None
  }

  final case class InvalidRequest(message: String) extends McpError.ProtocolKind {
    override val code: RpcErrorCode = RpcErrorCode.InvalidRequest
    override val data: Option[Json] = None
  }

  final case class MethodNotFound(method: String) extends McpError.ProtocolKind {
    override val code: RpcErrorCode = RpcErrorCode.MethodNotFound
    override val message: String = s"method not found: $method"
    override val data: Option[Json] = None
  }

  final case class InvalidParams(param: String, detail: String) extends McpError.ProtocolKind {
    override val code: RpcErrorCode = RpcErrorCode.InvalidParams
    override val message: String = s"error with input param '$param' : $detail"
    override val data: Option[Json] = None
  }

  final case class InvalidTool(toolName: String) extends McpError.ProtocolKind {
    override val code: RpcErrorCode = RpcErrorCode.InvalidParams
    override val message: String = s"invalid tool '$toolName'"
    override val data: Option[Json] = None
  }

  final case class UnsupportedProtocolVersion(requested: API.ProtocolVersion, supported: List[API.ProtocolVersion]) extends McpError.ProtocolKind {
    override val code: RpcErrorCode = RpcErrorCode.UnsupportedProtocolVersion
    override val message: String = s"unsupported protocol version: ${requested.value}"
    override val data: Option[Json] =
      Json.obj(
        "requested" -> JsonSchema[API.ProtocolVersion].jsonEncoder.encodeJsonAST(requested),
        "supported" -> Json.Arr(supported.map(JsonSchema[API.ProtocolVersion].jsonEncoder.encodeJsonAST).toArraySeq),
      ).some
  }

  final case class MissingRequiredClientCapability(capability: String) extends McpError.ProtocolKind {
    override val code: RpcErrorCode = RpcErrorCode.MissingRequiredClientCapability
    override val message: String = s"missing required client capability: $capability"
    override val data: Option[Json] = None
  }

  final case class InternalError(detail: Option[String]) extends McpError.ProtocolKind {
    override val code: RpcErrorCode = RpcErrorCode.InternalError
    override val message: String = detail.fold("internal error")(d => s"internal error: $d")
    override val data: Option[Json] = None
  }

  /** No / invalid credentials — the HTTP layer answers `401` + `WWW-Authenticate`. */
  final case class Unauthorized(message: String) extends McpError.UnauthorizedKind {
    override val code: RpcErrorCode = RpcErrorCode.Unauthorized
    override val data: Option[Json] = None
  }

  /** Authenticated but not permitted — the HTTP layer answers `403` + `WWW-Authenticate`. */
  final case class Forbidden(message: String) extends ForbiddenKind {
    override val code: RpcErrorCode = RpcErrorCode.Forbidden
    override val data: Option[Json] = None
  }

}
