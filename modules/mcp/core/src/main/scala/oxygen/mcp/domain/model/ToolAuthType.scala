package oxygen.mcp.domain.model

import oxygen.core.typeclass.StrictEnum

/** Whether a derived tool's parameters require the caller to be authenticated. Ordered by "how much auth". */
enum ToolAuthType derives StrictEnum {

  // Declaration order = increasing auth, so `Ordering.by(_.ordinal)` / `max` picks the strongest.
  case NoAuth, OptionalAuth, RequiredAuth

  /** Weaken a required-auth param to optional (an `Option[_]` of it does not force auth). */
  final def optionalAuth: ToolAuthType = this match
    case ToolAuthType.RequiredAuth => ToolAuthType.OptionalAuth
    case ToolAuthType.OptionalAuth => ToolAuthType.OptionalAuth
    case ToolAuthType.NoAuth       => ToolAuthType.NoAuth

  final def requiresAuth: Boolean = this match
    case ToolAuthType.RequiredAuth => true
    case ToolAuthType.OptionalAuth => false
    case ToolAuthType.NoAuth       => false

}
object ToolAuthType {

  given Ordering[ToolAuthType] = Ordering.by(_.ordinal)

  def max(types: Seq[ToolAuthType]): ToolAuthType = types.maxOption.getOrElse(ToolAuthType.NoAuth)

}
