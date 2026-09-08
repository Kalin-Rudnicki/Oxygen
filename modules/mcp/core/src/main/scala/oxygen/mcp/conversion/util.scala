package oxygen.mcp.conversion

import oxygen.json.*
import oxygen.mcp.domain.model.McpError
import oxygen.predef.core.*

object util {

  extension (self: Json)
    def jsonObjectOrFail: Either[McpError, Json.Obj] = self match
      case self: Json.Obj => self.asRight
      case _              => McpError.ParseError("expected a json object").asLeft

  extension (self: Json.Obj)
    def findField(field: String): Option[Json] =
      self.value.collectFirst { case (`field`, value) => value }
    def decodeOptional[A: JsonDecoder as dec](field: String): Either[McpError, Option[A]] =
      self.findField(field) match {
        case Some(value) => dec.decodeJsonAST(value).bimap(e => McpError.ParseError(s"Error decoding field `$field`: ${e.getMessage}"), _.some)
        case None        => None.asRight
      }
    def decodeRequired[A: JsonDecoder as dec](field: String): Either[McpError, A] =
      self.findField(field) match {
        case Some(value) => dec.decodeJsonAST(value).leftMap { e => McpError.ParseError(s"Error decoding field `$field`: ${e.getMessage}") }
        case None        =>
          dec.onMissingFromObject match {
            case Some(value) => value.asRight
            case None        => McpError.ParseError(s"Missing required field `$field`").asLeft
          }
      }

}
