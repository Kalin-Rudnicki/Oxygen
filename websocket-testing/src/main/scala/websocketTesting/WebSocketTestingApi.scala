package websocketTesting

import oxygen.http.client.DeriveClient
import oxygen.http.core.*
import oxygen.http.websocket.*
import oxygen.schema.JsonSchema
import zio.*
import zio.stream.*

/**
  * The websocket routes, as a derived `Api` trait — served by [[LiveWebSocketTestingApi]] and driven by the
  * derived client in [[ClientApp]]. One route per way a connection can open/close:
  *
  * {{{
  *   route     | open                    | close
  *   ----------|-------------------------|---------------------------------------------------------------------
  *   /ws/1     | greets                  | echoes; `end` → the handler closes (1000, no reason)
  *   /ws/2     | greets                  | echoes; after 3 messages the handler FAILS QuotaReached → 4002 + json reason
  *   /ws/3     | init FAILS NotAllowed   | → 1008 + json reason, before any message
  *   /ws/4     | greets                  | echoes; `die` → the handler DIES → the derivation closes 1011 "internal error"
  *   /ws/5     | silent                  | ignores everything; ends only when the client closes
  *   /ws/6     | sends burst-1..10       | then closes 1000 "burst complete" explicitly
  *   /ws/7/%   | greets by path + query  | echoes; `end` → closes
  *   /ws/8     | says "bye"              | the handler RETURNS without closing → the derivation closes 1000
  *   /ws/9     | (binary)                | echoes every binary message reversed; ends when the client closes
  *   /ws/10    | (server → text stream)  | on any message sends ONE fragmented message of 3 parts, then closes
  * }}}
  */
trait WebSocketTestingApi derives DeriveClient {

  @route.get("/ws/1")
  def echo(): WebSocket[Nothing, String, String]

  @route.get("/ws/2")
  def quota(): WebSocket[WebSocketTestingApi.TestError, String, String]

  @route.get("/ws/3")
  def rejected(): WebSocket[WebSocketTestingApi.TestError, String, String]

  @route.get("/ws/4")
  def crash(): WebSocket[Nothing, String, String]

  @route.get("/ws/5")
  def silent(): WebSocket[Nothing, String, String]

  @route.get("/ws/6")
  def firehose(): WebSocket[Nothing, String, String]

  @route.get("/ws/7/%")
  def greet(
      @param.path name: String,
      @param.query greeting: Option[String],
  ): WebSocket[Nothing, String, String]

  @route.get("/ws/8")
  def returns(): WebSocket[Nothing, String, String]

  @route.get("/ws/9")
  def bytes(): WebSocket[Nothing, Chunk[Byte], Chunk[Byte]]

  @route.get("/ws/10")
  def fragments(): WebSocket[Nothing, String, UStream[String]]

}
object WebSocketTestingApi {

  enum TestError derives WebSocketCloseCodes, JsonSchema {
    @wsStatusCode(4002) case QuotaReached(limit: Int)
    @wsStatusCode(1008) case NotAllowed(reason: String)
  }

}
