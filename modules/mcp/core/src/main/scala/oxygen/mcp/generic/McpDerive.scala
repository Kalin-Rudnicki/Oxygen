package oxygen.mcp.generic

import oxygen.json.*
import oxygen.mcp.api.model as API
import oxygen.mcp.domain.*
import oxygen.mcp.domain.model.*
import oxygen.mcp.typeclass.*
import oxygen.meta.{*, given}
import oxygen.predef.core.*
import oxygen.quoted.*
import scala.quoted.*
import zio.*

/**
  * Derives one [[McpTool]] per abstract method of a trait `Api`, on a codec layer that mirrors
  * oxygen-http's generic derivation ([[oxygen.http.core.generic.RouteRepr]] / `DerivedServerEndpointImpl`):
  *   - each parameter becomes an [[McpParamCodec]] (model-supplied json, or an injected principal /
  *     tool-input), which both contributes to the tool's `inputSchema` and decodes a `tools/call`;
  *   - the result is encoded through an [[McpToolResponseSchema.Success]] (for `A`) and, on a typed failure,
  *     an [[McpToolResponseSchema.Failure]] (for `E`) — by default `E` becomes a successful `isError` result
  *     the model can self-correct from; a consumer's custom `Failure` can instead force it into a protocol
  *     [[McpError]] that surfaces at the transport (e.g. an auth error -> `401`);
  *   - `@mcpDoc` on the method / a parameter flows into the tool / property `description`.
  *
  * Each tool method must:
  *   - take a single (possibly empty) parameter list, every model-supplied param having a `JsonSchema`;
  *   - return `zio.ZIO[Scope | Any, E, A]` (e.g. `URIO[Scope, A]`), with a `JsonSchema` for `A` (and,
  *     unless `E` is `Nothing`, for `E`).
  *
  * The public entrypoint is [[oxygen.mcp.domain.DeriveMcp]] (`trait MyApi derives DeriveMcp`), which
  * calls [[derivedImpl]] to produce a `DeriveMcp[Api]` bundling the derived tools as an [[McpTools]].
  */
object McpDerive {

  def derivedImpl[Api: Type](using Quotes): Expr[DeriveMcp[Api]] = {
    val apiTpe: TypeRepr = TypeRepr.of[Api]
    val apiSym: Symbol = apiTpe.typeSymbol

    if !apiSym.flags.is(Flags.Trait) then report.errorAndAbort(s"DeriveMcp.derived: ${apiTpe.showAnsiCode} must be a trait")

    val methods: List[Symbol] = apiSym.declaredMethods.filter(_.flags.is(Flags.Deferred))

    if methods.isEmpty then report.errorAndAbort(s"DeriveMcp.derived: ${apiTpe.showAnsiCode} has no abstract tool methods")

    // Every abstract method is a tool; abort (don't silently drop) on a shape the derivation can't handle.
    methods.foreach { m =>
      if m.paramSymss.sizeIs > 1 then
        report.errorAndAbort(s"DeriveMcp.derived: tool method `${m.name}` must take a single (possibly empty) parameter list")
      if m.paramSymss.exists(_.exists(_.isTypeParam)) then
        report.errorAndAbort(s"DeriveMcp.derived: tool method `${m.name}` must not be generic (type parameters are not supported)")
    }

    val derivedTools: List[Expr[McpTool[Api]]] = methods.map { m => toolExpr[Api](apiTpe, m) }

    val toolsExpr: Expr[List[McpTool[Api]]] = Expr.ofList(derivedTools)
    val tagExpr: Expr[Tag[Api]] =
      Expr.summon[Tag[Api]].getOrElse(report.errorAndAbort(s"DeriveMcp: no given zio.Tag[${apiTpe.showAnsiCode}]"))

    '{
      new DeriveMcp[Api] {
        private lazy val cachedTools: List[McpTool[Api]] = $toolsExpr
        override def tools: McpTools[Api] = McpTools.of[Api]($tagExpr)(Growable.many(cachedTools))
      }
    }
  }

  /** One derived param: its name, type, and `@mcpDoc` (if any). */
  private final case class ParamRepr(name: String, tpe: TypeRepr, doc: Option[String]) {

    type T
    given Type[T] = tpe.asTypeOf

    def paramCodec(toolName: String)(using Quotes): Expr[McpParamCodec[T]] =
      Expr.summon[McpParamCodec[T]].getOrElse {
        Expr.summon[McpFieldParamCodec[T]] match {
          case Some(fieldParamCodecExpr) => '{ $fieldParamCodecExpr.named(${ Expr(name) }, ${ Expr(doc) }) }
          case None                      => report.errorAndAbort(s"McpDerive: no given oxygen.mcp.typeclass.McpFieldParamCodec[${tpe.showAnsiCode}] for param '$name' of tool '$toolName'")
        }
      }

    def withInstance(toolName: String)(using Quotes): ParamReprWithInstance =
      ParamReprWithInstance(this)(this.paramCodec(toolName))

  }

  private final class ParamReprWithInstance(val param: ParamRepr)(val inst: Expr[McpParamCodec[param.T]]) {

    def cacheInstance[A: Type](f: ParamReprWithInstance => Expr[A])(using Quotes): Expr[A] =
      ValDef.companion.letExpr[McpParamCodec[param.T], A](s"instance_param_${param.name}", inst, ValDef.ValType.LazyVal) { cachedInst =>
        f(ParamReprWithInstance(param)(cachedInst))
      }

  }

  private final case class ToolFunction(
      m: Symbol,
      toolDoc: Option[String],
      hasParamList: Boolean,
      params: List[ParamRepr],
      errTpe: TypeRepr,
      succTpe: TypeRepr,
      envTpe: TypeRepr,
  ) {

    type R >: Scope
    type E
    type A
    given Type[R] = envTpe.asTypeOf
    given Type[E] = errTpe.asTypeOf
    given Type[A] = succTpe.asTypeOf

    val toolName: String = m.name

    def withInstances(using Quotes): ToolFunctionWithInstances =
      ToolFunctionWithInstances(this)(
        params.map(_.withInstance(toolName)),
        summonResponse[McpToolResponseSchema.Failure[E]](s"tool `$toolName` error channel"),
        summonResponse[McpToolResponseSchema.Success[A]](s"tool `$toolName` success channel"),
      )

  }

  private final class ToolFunctionWithInstances(val fun: ToolFunction)(
      val params: List[ParamReprWithInstance],
      val errInst: Expr[McpToolResponseSchema.Failure[fun.E]],
      val succInst: Expr[McpToolResponseSchema.Success[fun.A]],
  ) {

    private def loopCache[A: Type](
        paramQueue: List[ParamReprWithInstance],
        cachedParamRStack: List[ParamReprWithInstance],
        cachedErrInst: Expr[McpToolResponseSchema.Failure[fun.E]],
        cachedSuccInst: Expr[McpToolResponseSchema.Success[fun.A]],
        f: ToolFunctionWithInstances => Expr[A],
    )(using Quotes): Expr[A] =
      paramQueue match {
        case head :: tail => head.cacheInstance[A] { cachedHead => loopCache[A](tail, cachedHead :: cachedParamRStack, errInst, succInst, f) }
        case Nil          =>
          val cachedInstances: ToolFunctionWithInstances = ToolFunctionWithInstances(fun)(cachedParamRStack.reverse, cachedErrInst, cachedSuccInst)
          f(cachedInstances)
      }

    def cacheInstances[A: Type](f: ToolFunctionWithInstances => Expr[A])(using Quotes): Expr[A] =
      ValDef.companion.letExpr[McpToolResponseSchema.Failure[fun.E], A](s"instance_failure", errInst, ValDef.ValType.LazyVal) { cachedErrInst =>
        ValDef.companion.letExpr[McpToolResponseSchema.Success[fun.A], A](s"instance_success", succInst, ValDef.ValType.LazyVal) { cachedSuccInst =>
          loopCache[A](params, Nil, cachedErrInst, cachedSuccInst, f)
        }
      }

    private def loopParseAndApplyParams(
        inputExpr: Expr[McpToolInput],
        argsExpr: Expr[Json],
    )(
        paramQueue: List[ParamReprWithInstance],
        parsedRStack: List[Term],
        f: Quotes ?=> List[Term] => Expr[ZIO[fun.R, fun.E, fun.A]],
    )(using q: Quotes): Expr[ZIO[fun.R, McpError, McpToolResult]] =
      paramQueue match {
        case head :: tail =>
          '{
            McpParamCodec.runParam[fun.R, head.param.T, McpToolResult](${ head.inst }, $argsExpr, $inputExpr) { value =>
              ${ loopParseAndApplyParams(inputExpr, argsExpr)(tail, ('value).toTerm :: parsedRStack, f) }
            }
          }
        case Nil =>
          '{
            McpToolResponseSchema.run[fun.R, fun.E, fun.A](
              effect = ${ f(using q)(parsedRStack.reverse) },
              success = $succInst,
              failure = $errInst,
            )
          }
      }

    private def parseAndApplyParams(
        inputExpr: Expr[McpToolInput],
        argsExpr: Expr[Json],
    )(f: Quotes ?=> List[Term] => Expr[ZIO[fun.R, fun.E, fun.A]])(using Quotes): Expr[ZIO[fun.R, McpError, McpToolResult]] =
      loopParseAndApplyParams(
        inputExpr = inputExpr,
        argsExpr = argsExpr,
      )(
        paramQueue = params,
        parsedRStack = Nil,
        f = f,
      )

    private def applyParams[Api: Type](
        apiExpr: Expr[Api],
        parsedParams: List[Term],
    )(using Quotes): Expr[ZIO[fun.R, fun.E, fun.A]] = {
      val select: Term = apiExpr.toTerm.select(fun.m)
      val callTerm: Term = if fun.hasParamList then select.appliedToArgs(parsedParams) else select
      callTerm.asExprOf[ZIO[fun.R, fun.E, fun.A]]
    }

    def parseAndCallFunction[Api: Type](
        apiExpr: Expr[Api],
        inputExpr: Expr[McpToolInput],
        argsExpr: Expr[Json],
    )(using Quotes): Expr[ZIO[fun.R, McpError, McpToolResult]] =
      parseAndApplyParams(
        inputExpr,
        argsExpr,
      ) { parsedParams => applyParams(apiExpr, parsedParams) }

  }

  private def toolExpr[Api: Type](apiTpe: TypeRepr, m: Symbol)(using Quotes): Expr[McpTool[Api]] = {
    val (params, resType, hasParamList): (List[ParamRepr], TypeRepr, Boolean) =
      apiTpe.memberType(m) match {
        case mt: MethodType =>
          val paramSyms: List[Symbol] = m.paramSymss.flatten.filter(s => !s.isTypeParam)
          val ps: List[ParamRepr] =
            mt.paramNames.zip(mt.paramTypes).zipWithIndex.map { case ((pn, pt), idx) =>
              ParamRepr(pn, pt.dealias, paramSyms.lift(idx).flatMap(_.annotations.optionalOfValue[mcpDoc].map(_.doc)))
            }
          (ps, mt.resType, true)
        case other =>
          (Nil, other, false)
      }

    // Robustly extract the typed error `E` / success `A` from the method's ZIO return type, mirroring
    // oxygen-http's `RouteRepr.deriveRequired` (both a `Scope`- and `Any`-env ZIO are accepted).
    val (envTpe, errTpe, succTpe): (TypeRepr, TypeRepr, TypeRepr) =
      resType.widen.dealias.asType match {
        case '[ZIO[Any, e, a]]   => (TypeRepr.of[Any], TypeRepr.of[e], TypeRepr.of[a])
        case '[ZIO[Scope, e, a]] => (TypeRepr.of[Scope], TypeRepr.of[e], TypeRepr.of[a])
        case '[ZIO[r, ?, ?]]     =>
          report.errorAndAbort(s"McpDerive: tool method `${m.name}` returns a ZIO whose R type is not `Scope` or `Any`: ${TypeRepr.of[r].showAnsiCode}")
        case _ =>
          report.errorAndAbort(s"McpDerive: tool method `${m.name}` must return zio.ZIO[Scope | Any, E, A] (e.g. URIO[Scope, A]); got ${resType.showAnsiCode}")
      }

    val toolDoc: Option[String] = m.annotations.optionalOfValue[mcpDoc].map(_.doc)

    val toolFunction: ToolFunction =
      ToolFunction(
        m = m,
        toolDoc = toolDoc,
        hasParamList = hasParamList,
        params = params,
        errTpe = errTpe,
        succTpe = succTpe,
        envTpe = envTpe,
      )

    val toolFunctionWithInstances: ToolFunctionWithInstances = toolFunction.withInstances

    toolFunctionWithInstances.cacheInstances { toolFunctionWithInstances =>
      '{
        lazy val allParamCodecs: List[McpParamCodec[?]] =
          ${ Expr.ofList(toolFunctionWithInstances.params.map(_.inst)) }

        McpTool[Api](
          tool = API.response.Tool(
            name = ${ Expr(toolFunctionWithInstances.fun.toolName) },
            title = None,
            description = ${ Expr(toolFunctionWithInstances.fun.toolDoc) },
            inputSchema = API.response.ToolInputSchema.fromParams(allParamCodecs.flatMap(_.inputParam)),
            outputSchema = None,
            annotations = None,
            icons = None,
          ),
          authType = ToolAuthType.max(allParamCodecs.map(_.authType)),
          handle = { api => input =>
            val args: Json = input.arguments
            ${ toolFunctionWithInstances.parseAndCallFunction[Api]('api, 'input, 'args) }
          },
        )
      }
    }
  }

  private def summonResponse[T: Type](what: String)(using Quotes): Expr[T] =
    Expr.summon[T].getOrElse(report.errorAndAbort(s"McpDerive: no given ${TypeRepr.of[T].showAnsiCode} for $what"))

}
