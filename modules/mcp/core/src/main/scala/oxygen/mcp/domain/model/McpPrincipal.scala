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
    * case-insensitively (per RFC 7235); the token is trimmed and rejected if empty or containing any
    * whitespace (a bearer `token68` has none), so `"Bearer "`, `"Bearer  "` and `"Bearer \t"` are *not*
    * principals — that would be an auth bypass.
    */
  def decodeOption(value: String): Option[McpPrincipal] =
    Option
      .when(value.regionMatches(true, 0, scheme, 0, scheme.length))(value.substring(scheme.length).trim)
      .filter(t => t.nonEmpty && !t.exists(_.isWhitespace))

}
