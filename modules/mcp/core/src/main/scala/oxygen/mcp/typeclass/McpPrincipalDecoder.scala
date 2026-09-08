package oxygen.mcp.typeclass

import oxygen.mcp.domain.model.*
import oxygen.predef.core.*
import oxygen.schema.PlainTextSchema

/**
  * How a derived tool obtains its injected "who is calling" parameter of type `A` from the transport-level
  * [[McpPrincipal]] the HTTP layer resolved.
  *
  * [[oxygen.mcp.generic.McpDerive]] treats any tool parameter whose type has a given `McpPrincipalDecoder`
  * as an *injected, authentication-requiring* parameter: it is supplied from [[McpToolInput.principal]]
  * rather than decoded from the `tools/call` arguments, is excluded from the tool's `inputSchema`, and marks
  * the tool `requiresAuth` (a missing principal is a `401`). An `Option[A]` parameter is injected too but
  * does not require auth (`None` when the call is unauthenticated).
  *
  * `mcp-core` ships only the identity instance for [[McpPrincipal]] itself. A consumer with its own typed
  * token gives an instance for that type — typically [[McpPrincipalDecoder.fromPlainText]], re-decoding the
  * raw [[McpPrincipal.token]] through the type's `PlainTextSchema` — so its tools can take the domain type
  * directly instead of the generic principal.
  *
  * Covariant: a decoder for a subtype serves a param of the supertype (e.g. a `TypedJWT`'s bare-`Token`
  * variant decoder satisfies a param typed as the JWT itself).
  */
trait McpPrincipalDecoder[+A] {

  /** Turn the resolved principal into `A`; a `Left` is the protocol error the call fails with. */
  def decode(principal: McpPrincipal): Either[McpError, A]

  final def map[B](ab: A => B): McpPrincipalDecoder[B] = McpPrincipalDecoder.Mapped(this, ab)
  final def mapOrFail[B](ab: A => Either[McpError, B]): McpPrincipalDecoder[B] = McpPrincipalDecoder.MappedOrFail(this, ab)

  final def mapOrFailOption[B](ab: A => Option[B]): McpPrincipalDecoder[B] = this.mapOrFail(ab(_).toRight(McpError.Unauthorized("unauthorized")))
  final def mapOrFailMessage[B](ab: A => Either[String, B]): McpPrincipalDecoder[B] = this.mapOrFail(ab(_).leftMap(McpError.Unauthorized(_)))

}
object McpPrincipalDecoder extends McpPrincipleDecoderLowPriority.LowPriority1 {

  inline def apply[A: McpPrincipalDecoder as inst]: McpPrincipalDecoder[A] = inst

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Givens
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  /** The generic principal itself. */
  given principal: McpPrincipalDecoder[McpPrincipal] = PrincipleDecoder

  //////////////////////////////////////////////////////////////////////////////////////////////////////
  //      Instances
  //////////////////////////////////////////////////////////////////////////////////////////////////////

  sealed trait Special[A] extends McpPrincipalDecoder[A]

  case object PrincipleDecoder extends McpPrincipalDecoder.Special[McpPrincipal] {

    /** Turn the resolved principal into `A`; a `Left` is the protocol error the call fails with. */
    override def decode(principal: McpPrincipal): Either[McpError, McpPrincipal] = principal.asRight
  }

  final case class FromPlainText[A](schema: PlainTextSchema[A]) extends McpPrincipalDecoder.Special[McpAuth[A]] {
    override def decode(principal: McpPrincipal): Either[McpError, McpAuth[A]] =
      schema.decode(principal.unwrap).bimap(McpError.Unauthorized(_), McpAuth(_))
  }

  sealed trait Transformed[A] extends McpPrincipalDecoder[A]

  final case class Mapped[A, B](a: McpPrincipalDecoder[A], ab: A => B) extends McpPrincipalDecoder.Transformed[B] {
    override def decode(principal: McpPrincipal): Either[McpError, B] = a.decode(principal).map(ab)
  }

  final case class MappedOrFail[A, B](a: McpPrincipalDecoder[A], ab: A => Either[McpError, B]) extends McpPrincipalDecoder.Transformed[B] {
    override def decode(principal: McpPrincipal): Either[McpError, B] = a.decode(principal).flatMap(ab)
  }

}

//////////////////////////////////////////////////////////////////////////////////////////////////////
//      LowPriority
//////////////////////////////////////////////////////////////////////////////////////////////////////

object McpPrincipleDecoderLowPriority {

  trait LowPriority1 {

    /**
      * Decode the raw [[McpPrincipal.token]] with the given `PlainTextSchema[A]`. The token is the BARE bearer
      * (the `Bearer ` scheme is stripped by the HTTP layer), so for a `TypedJWT` pass its bare-token variant's
      * schema (`X.Token.schema` / `X.TokenOrBearer.schema`), not the default `Authorization`-header one, which
      * only accepts the `Bearer …` form. A decode failure is an [[McpError.Unauthorized]].
      */
    given plainText: [A: PlainTextSchema as schema] => McpPrincipalDecoder[McpAuth[A]] = McpPrincipalDecoder.FromPlainText(schema)

  }

}
