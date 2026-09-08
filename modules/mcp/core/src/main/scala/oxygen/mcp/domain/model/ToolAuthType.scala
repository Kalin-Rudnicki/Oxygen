package oxygen.mcp.domain.model

sealed abstract class ToolAuthType(final val ord: Int) {

  final def requireOptionalAuth: ToolAuthType = this match
    case ToolAuthType.RequiredAuth => ToolAuthType.RequiredAuth
    case ToolAuthType.OptionalAuth => ToolAuthType.RequiredAuth
    case ToolAuthType.NoAuth       => ToolAuthType.NoAuth

  final def optionalAuth: ToolAuthType = this match
    case ToolAuthType.RequiredAuth => ToolAuthType.OptionalAuth
    case ToolAuthType.OptionalAuth => ToolAuthType.OptionalAuth
    case ToolAuthType.NoAuth       => ToolAuthType.NoAuth

  final def maybeAuth: Boolean = this match
    case ToolAuthType.RequiredAuth => true
    case ToolAuthType.OptionalAuth => true
    case ToolAuthType.NoAuth       => false

  final def requiresAuth: Boolean = this match
    case ToolAuthType.RequiredAuth => true
    case ToolAuthType.OptionalAuth => false
    case ToolAuthType.NoAuth       => false

}
object ToolAuthType {

  case object RequiredAuth extends ToolAuthType(2)
  case object OptionalAuth extends ToolAuthType(1)
  case object NoAuth extends ToolAuthType(0)

  given Ordering[ToolAuthType] = Ordering.by(_.ord)

  def max(types: Seq[ToolAuthType]): ToolAuthType = types.maxOption.getOrElse(ToolAuthType.NoAuth)

}
