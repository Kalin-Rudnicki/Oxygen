package oxygen.mcp.domain

import oxygen.json.Json
import oxygen.mcp.api.model as API
import oxygen.mcp.domain.model.*
import oxygen.mcp.typeclass.*
import zio.*

/** `tools/call` — version-gate, resolve the tool via the provider, run it, and render the result. */
final class ToolsCallHandler(provider: McpToolProvider.Applied, config: McpServer.Config) extends McpMethodHandler {

  override protected type TypedIn = ToolsCallRequest
  override protected type TypedOut = ToolsCallResult

  override protected val requestCodec: McpRequestCodec[ToolsCallRequest] = summon
  override protected val responseCodec: McpResponseCodec[ToolsCallResult] = summon

  override protected def handleRequest(in: ToolsCallRequest): ZIO[Scope, McpError, ToolsCallResult] =
    for {
      _ <- config.versionGateFail(in._meta)
      tool <- provider.getTool(in.params.name, in.principal)
      input = McpToolInput(
        arguments = in.params.arguments.getOrElse(API.request.ToolArguments.wrap(Json.obj())),
        meta = in._meta,
        principal = in.principal,
      )
      res <- tool.handle(input)
    } yield ToolsCallResult(
      in.id,
      API.response.CallToolResponse(
        resultType = API.response.ResultType.Complete,
        content = res.content,
        structuredContent = res.structuredContent,
        isError = Some(res.isError),
      ),
    )

}
