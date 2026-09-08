package oxygen.mcp.domain

import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import oxygen.predef.core.*
import zio.*

final class McpRequestHandler(private val handlers: Map[String, McpMethodHandler]) {

  def ++(that: McpRequestHandler): McpRequestHandler =
    McpRequestHandler(this.handlers ++ that.handlers)

  def handle(rawIn: API.request.RootServerRequest, principal: Option[McpPrincipal]): ZIO[Scope, McpError, API.response.RootServerResponse] =
    handlers.get(rawIn.method) match {
      case Some(methodHandler) => methodHandler.handle(rawIn, principal)
      case None                => ZIO.fail { McpError.MethodNotFound(rawIn.method) }
    }

  def safeHandle(rawIn: API.request.RootServerRequest, principal: Option[McpPrincipal]): ZIO[Scope, McpError.SpecialKind, API.response.RootServerResponse] =
    McpRequestHandler.safe(rawIn.id.getOrElse(API.RequestId.unknown)) { handle(rawIn, principal) }

}
object McpRequestHandler {

  def of(handlers: McpMethodHandler*): McpRequestHandler =
    McpRequestHandler(handlers.map { h => (h.method, h) }.toMap)

  /**
    * Collapse a dispatch effect's `McpError` channel to only [[McpError.SpecialKind]] (auth errors the HTTP
    * layer surfaces as `401`/`403`): a [[McpError.ProtocolKind]] error becomes a **successful**
    * [[API.response.RootServerResponse]] — the JSON-RPC error body (HTTP `200`) echoing the request `id` —
    * while a defect is caught and reported as an `InternalError` protocol error (also rendered into the body).
    */
  def safe(id: API.RequestId)(effect: ZIO[Scope, McpError, API.response.RootServerResponse]): ZIO[Scope, McpError.SpecialKind, API.response.RootServerResponse] =
    effect
      .catchAllCause { cause =>
        cause.failureOption match {
          case Some(mcpError) => ZIO.fail { mcpError }
          case None           =>
            cause.defects.headOption match {
              case Some(defect) => ZIO.fail { McpError.InternalError(defect.safeGetMessage.some) }
              case None         => ZIO.fail { McpError.InternalError(None) }
            }
        }
      }
      .catchAll {
        case protocol: McpError.ProtocolKind => ZIO.succeed { McpCodec.renderResponse(id, protocol) }
        case special: McpError.SpecialKind   => ZIO.fail { special }
      }

}
