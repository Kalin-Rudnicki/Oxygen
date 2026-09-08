package oxygen.mcp.api.model.response

import oxygen.json.*
import oxygen.schema.JsonSchema

/**
  * The encoded body of a server response (MCP `2026-07-28`) — the method-specific result payload
  * ([[ServerDiscoverResponse]] / [[ListToolsResponse]] / [[CallToolResponse]]) after it has been
  * encoded at the dispatcher boundary. Opaque (`<: Json`) so a response body can't be silently
  * swapped for any other free-form json, yet still usable as a [[oxygen.json.Json]] without
  * unwrapping (it flows straight into [[SuccessResponse.result]]).
  */
opaque type ServerResult = Json
object ServerResult {
  def wrap(json: Json): ServerResult = json
  extension (self: ServerResult) def unwrap: Json = self
  given JsonSchema[ServerResult] = JsonSchema.json
}
