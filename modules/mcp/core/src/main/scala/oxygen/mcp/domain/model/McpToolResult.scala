package oxygen.mcp.domain.model

import oxygen.json.Json
import oxygen.mcp.api.model as API
import oxygen.predef.core.*

/**
  * The outcome of running a tool (domain) — mapped to the wire `CallToolResponse` at the boundary. Per
  * MCP, a tool-execution error is a *result* with `isError = true` (not a JSON-RPC protocol error), so
  * the model can see it and self-correct.
  */
final case class McpToolResult(
    content: List[API.response.ContentBlock],
    structuredContent: Option[API.response.StructuredContent],
    isError: Boolean,
)
object McpToolResult {

  def text(value: String, isError: Boolean): McpToolResult =
    McpToolResult(API.response.ContentBlock.Text(value, None) :: Nil, None, isError = isError)

  def json(value: Json, isError: Boolean): McpToolResult =
    McpToolResult(value.toTextContent :: Nil, value.toStructuredContent, isError = isError)

  extension (self: Json) {

    def toStructuredContent: Option[API.response.StructuredContent] = self match
      case self: Json.Obj => API.response.StructuredContent.wrap(self).some
      case _              => None

    def toTextContent: API.response.ContentBlock.Text = self match
      case Json.Str(value) => API.response.ContentBlock.Text(value, None)
      case _               => API.response.ContentBlock.Text(self.showCompact, None)

  }

}
