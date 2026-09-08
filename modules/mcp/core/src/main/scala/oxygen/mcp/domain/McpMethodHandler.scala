package oxygen.mcp.domain

import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import oxygen.mcp.typeclass.*
import zio.*

trait McpMethodHandler {

  protected type TypedIn
  protected type TypedOut

  protected val requestCodec: McpRequestCodec[TypedIn]
  protected val responseCodec: McpResponseCodec[TypedOut]

  protected def handleRequest(in: TypedIn): ZIO[Scope, McpError, TypedOut]

  final def method: String = requestCodec.method

  final def handle(rawIn: API.request.RootServerRequest, principal: Option[McpPrincipal]): ZIO[Scope, McpError, API.response.RootServerResponse] =
    ZIO.uninterruptibleMask { restore =>
      for {
        typedIn <- ZIO.fromEither { requestCodec.decode(rawIn, principal) }
        typedOut <- restore { handleRequest(typedIn) }
        rawOut = responseCodec.encode(typedOut)
      } yield rawOut
    }

  final def safeHandle(rawIn: API.request.RootServerRequest, principal: Option[McpPrincipal]): ZIO[Scope, McpError.SpecialKind, API.response.RootServerResponse] =
    McpRequestHandler.safe(rawIn.id.getOrElse(API.RequestId.unknown)) { handle(rawIn, principal) }

}
