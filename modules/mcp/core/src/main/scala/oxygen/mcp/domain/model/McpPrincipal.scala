package oxygen.mcp.domain.model

/**
  * The authenticated caller, as resolved by the transport: the bare bearer token itself (the `Bearer `
  * scheme stripped). The dispatcher never validates it — a present principal only means a token was sent;
  * whether that is sufficient is the [[oxygen.mcp.domain.McpToolProvider]]'s call.
  */
opaque type McpPrincipal = String
object McpPrincipal {

  extension (self: McpPrincipal) def unwrap: String = self

  private val scheme: String = "Bearer "

  /**
    * Extract the bearer token from an `Authorization` header value. The scheme is matched
    * case-insensitively (per RFC 7235) and an empty token is rejected (so a bare `"Bearer "` is *not* a
    * principal — that would be an auth bypass).
    */
  def decodeOption(value: String): Option[McpPrincipal] =
    Option
      .when(value.regionMatches(true, 0, scheme, 0, scheme.length))(value.substring(scheme.length))
      .filter(_.nonEmpty)

}
