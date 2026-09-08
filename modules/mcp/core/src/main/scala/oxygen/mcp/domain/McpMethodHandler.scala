package oxygen.mcp.domain

import oxygen.mcp.api.model.McpMethod
import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import oxygen.mcp.typeclass.*
import zio.*

/**
  * One MCP method: decode the raw envelope into its typed request via the [[McpRequestCodec]], run the
  * method, and encode the typed result via the [[McpResponseCodec]]. The two codecs are supplied as givens
  * at the extension site (each typed request/result carries its own).
  */
abstract class McpMethodHandler[TypedIn, TypedOut](using
    requestCodec: McpRequestCodec[TypedIn],
    responseCodec: McpResponseCodec[TypedOut],
) {

  protected def handleRequest(in: TypedIn): ZIO[Scope, McpError, TypedOut]

  /** Reject a request whose negotiated protocol version this server does not speak. */
  protected final def versionGate(supported: List[API.ProtocolVersion], meta: API.request.RequestMeta): IO[McpError, Unit] =
    if supported.contains(meta.protocolVersion) then ZIO.unit
    else ZIO.fail { McpError.UnsupportedProtocolVersion(meta.protocolVersion, supported) }

  final def method: McpMethod = requestCodec.method

  final def handle(rawIn: API.request.RootServerRequest, principal: Option[McpPrincipal]): ZIO[Scope, McpError, API.response.RootServerResponse] =
    for {
      typedIn <- ZIO.fromEither { requestCodec.decode(rawIn, principal) }
      typedOut <- handleRequest(typedIn)
      rawOut = responseCodec.encode(typedOut)
    } yield rawOut

}
