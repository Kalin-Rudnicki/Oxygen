package oxygen.mcp.conversion

import oxygen.json.*
import oxygen.predef.core.*

/**
  * Small json-object decode helpers for the api-model wire decoders. They fail with a plain `String`
  * message (the api layer stays free of the domain [[oxygen.mcp.domain.model.McpError]]); the dispatcher
  * lifts that message into an [[oxygen.mcp.domain.model.McpError.InvalidRequest]] for a structural failure.
  */
object util {

  extension (self: Json)
    def jsonObjectOrFail: Either[String, Json.Obj] = self match
      case self: Json.Obj => self.asRight
      case _              => "expected a json object".asLeft

  extension (self: Json.Obj)
    def decodeOptional[A: JsonDecoder as dec](field: String): Either[String, Option[A]] =
      self.valueMap.get(field) match {
        case Some(value) => dec.decodeJsonAST(value).bimap(e => s"Error decoding field `$field`: ${e.getMessage}", _.some)
        case None        => None.asRight
      }
    def decodeRequired[A: JsonDecoder as dec](field: String): Either[String, A] =
      self.valueMap.get(field) match {
        case Some(value) => dec.decodeJsonAST(value).leftMap { e => s"Error decoding field `$field`: ${e.getMessage}" }
        case None        =>
          dec.onMissingFromObject match {
            case Some(value) => value.asRight
            case None        => s"Missing required field `$field`".asLeft
          }
      }

}
