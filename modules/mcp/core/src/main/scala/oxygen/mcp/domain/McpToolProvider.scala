package oxygen.mcp.domain

import oxygen.mcp.domain.model.*
import oxygen.predef.core.*
import zio.*

/**
  * The auth + tool-visibility seam. `mcp-core` does the ABSOLUTE MINIMUM: the built-ins gate only on token
  * *presence* (a present bearer means "a token was sent", never "a valid token") and filter which tools an
  * unauthenticated caller may see. A consumer that wants real validation (verify the token, check scopes,
  * resolve a user) supplies its own `McpToolProvider` here — that is the intended and only place auth logic
  * belongs; neither [[McpServer]] nor the HTTP transport validates anything. A custom provider can also
  * shape the visible tool set (filter, or add tools) per principal.
  */
trait McpToolProvider {

  protected type S

  protected def initState(tools: ArraySeq[AppliedMcpTool]): RIO[Scope, S]

  protected def listTools(state: S, principal: Option[McpPrincipal]): IO[McpError, ArraySeq[AppliedMcpTool]]

  protected def getTool(state: S, toolName: String, principal: Option[McpPrincipal]): IO[McpError, AppliedMcpTool]

  final def init(tools: ArraySeq[AppliedMcpTool]): RIO[Scope, McpToolProvider.Applied] =
    initState(tools).map { state => new McpToolProvider.AppliedImpl[S](this, state) }

}
object McpToolProvider {

  val appliedLayer: RLayer[McpToolProvider & AppliedMcpTools, McpToolProvider.Applied] =
    ZLayer.scoped {
      for {
        provider <- ZIO.service[McpToolProvider]
        tools <- ZIO.service[AppliedMcpTools]
        appliedProvider <- provider.init(tools.arraySeq)
      } yield appliedProvider
    }

  private val missingAuth: McpError.Unauthorized = McpError.Unauthorized("authentication required")

  final case class BasicState(allTools: ArraySeq[AppliedMcpTool]) {
    val nonRequiredAuthTools: ArraySeq[AppliedMcpTool] = allTools.filterNot(_.authType.requiresAuth)

    val allToolMap: Map[String, AppliedMcpTool] = allTools.map { t => (t.tool.name, t) }.toMap

    def findTool(toolName: String): Option[AppliedMcpTool] = allToolMap.get(toolName)

    def getTool(toolName: String): IO[McpError, AppliedMcpTool] = findTool(toolName) match
      case Some(tool) => ZIO.succeed { tool }
      case None       => ZIO.fail { McpError.InvalidTool(toolName) }

    // doesnt actually check if the provided auth is valid, just that it exists
    // use something stronger if you REALLY need to protect your tools - this is just "good enough" to force auth if the token is missing
    def getTool(toolName: String, requestIsAuthed: Boolean): IO[McpError, AppliedMcpTool] =
      getTool(toolName).flatMap {
        case t if t.authType.requiresAuth && !requestIsAuthed => ZIO.fail { missingAuth }
        case t                                                => ZIO.succeed { t }
      }

  }

  trait Basic extends McpToolProvider {
    override protected final type S = BasicState
    override protected final def initState(tools: ArraySeq[AppliedMcpTool]): RIO[Scope, BasicState] = ZIO.succeed { BasicState(tools) }
  }

  /** No *list* filtering — every tool is listed regardless of auth — but a `requiresAuth` tool is still gated on token presence at call time. */
  case object NoPreFilter extends McpToolProvider.Basic {
    override protected def listTools(state: BasicState, principal: Option[McpPrincipal]): IO[McpError, ArraySeq[AppliedMcpTool]] = ZIO.succeed { state.allTools }
    override protected def getTool(state: BasicState, toolName: String, principal: Option[McpPrincipal]): IO[McpError, AppliedMcpTool] =
      state.getTool(toolName, requestIsAuthed = principal.nonEmpty)
  }

  case object FilterRequiredAuth extends McpToolProvider.Basic {
    override protected def listTools(state: BasicState, principal: Option[McpPrincipal]): IO[McpError, ArraySeq[AppliedMcpTool]] =
      if principal.nonEmpty then ZIO.succeed { state.allTools } else ZIO.succeed { state.nonRequiredAuthTools }
    override protected def getTool(state: BasicState, toolName: String, principal: Option[McpPrincipal]): IO[McpError, AppliedMcpTool] =
      state.getTool(toolName, requestIsAuthed = principal.nonEmpty)
  }

  case object AlwaysRequiredAuth extends McpToolProvider.Basic {
    override protected def listTools(state: BasicState, principal: Option[McpPrincipal]): IO[McpError, ArraySeq[AppliedMcpTool]] =
      if principal.nonEmpty then ZIO.succeed { state.allTools } else ZIO.fail { missingAuth }
    override protected def getTool(state: BasicState, toolName: String, principal: Option[McpPrincipal]): IO[McpError, AppliedMcpTool] =
      if principal.nonEmpty then state.getTool(toolName) else ZIO.fail { missingAuth }
  }

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Applied
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  trait Applied {
    def listTools(principal: Option[McpPrincipal]): IO[McpError, ArraySeq[AppliedMcpTool]]
    def getTool(toolName: String, principal: Option[McpPrincipal]): IO[McpError, AppliedMcpTool]
  }

  private final class AppliedImpl[_S](unapplied: McpToolProvider { type S = _S }, state: _S) extends McpToolProvider.Applied {
    override def listTools(principal: Option[McpPrincipal]): IO[McpError, ArraySeq[AppliedMcpTool]] =
      unapplied.listTools(state, principal)
    override def getTool(toolName: String, principal: Option[McpPrincipal]): IO[McpError, AppliedMcpTool] =
      unapplied.getTool(state, toolName, principal)
  }

}
