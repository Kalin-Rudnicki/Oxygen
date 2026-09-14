package websocketTesting

import oxygen.http.websocket.*
import websocketTesting.WebSocketTestingApi.TestError
import zio.*
import zio.stream.*

/** The server side of [[WebSocketTestingApi]]: every route is a [[WebSocket.Server]] built from a hub. */
final case class LiveWebSocketTestingApi() extends WebSocketTestingApi {

  private type Hub = WebSocketHub[String, String]

  /** Echo until `end`, then close from inside the handler. */
  private def echoLoop(name: String, hub: Hub): IO[WebSocketError, Unit] =
    hub.receiveStream.runForeach {
      case "end"   => ZIO.logInfo(s"$name.received.end -> hub.close (SERVER terminates)") *> hub.close
      case message => hub.send(s"echo: $message")
    }

  override def echo(): WebSocket[Nothing, String, String] =
    WebSocket.succeed { hub =>
      (hub.send("hello from /ws/1") *> echoLoop("ws1-echo", hub)).orDie
    }

  override def quota(): WebSocket[TestError, String, String] =
    WebSocket.succeed { hub =>
      Ref.make(0).flatMap { count =>
        hub.send("hello from /ws/2 (quota: 3 messages)").orDie *>
          hub.receiveStream.orDie.runForeach { message =>
            count.updateAndGet(_ + 1).flatMap { n =>
              hub.send(s"echo: $message").orDie *>
                ZIO.when(n >= 3) { ZIO.logInfo("ws2-quota.quota-reached -> fail QuotaReached") *> ZIO.fail(TestError.QuotaReached(3)) }
            }
          }
      }
    }

  override def rejected(): WebSocket[TestError, String, String] =
    WebSocket.make { ZIO.logInfo("ws3-reject.init -> fail NotAllowed") *> ZIO.fail(TestError.NotAllowed("not allowed")) } { (_, _) => ZIO.unit }

  override def crash(): WebSocket[Nothing, String, String] =
    WebSocket.succeed { hub =>
      hub.send("hello from /ws/4").orDie *>
        hub.receiveStream.orDie.runForeach {
          case "die"   => ZIO.logWarning("ws4-crash.received.die -> dying (defect)") *> ZIO.dieMessage("ws4-crash: handler died on purpose")
          case message => hub.send(s"echo: $message").orDie
        }
    }

  override def silent(): WebSocket[Nothing, String, String] =
    WebSocket.succeed { hub =>
      hub.receiveStream.orDie.runForeach { message => ZIO.logInfo(s"ws5-silent.ignoring : $message") }
    }

  override def firehose(): WebSocket[Nothing, String, String] =
    WebSocket.succeed { hub =>
      ZIO.foreachDiscard(1 to 10) { i => hub.send(s"burst-$i") }.orDie *>
        ZIO.logInfo("ws6-firehose.burst-sent -> close 1000 'burst complete'") *>
        hub.close(WebSocketCloseStatus.Protocol1xxx.NormalClosure, Some("burst complete")).orDie
    }

  override def greet(name: String, greeting: Option[String]): WebSocket[Nothing, String, String] =
    WebSocket.succeed { hub =>
      (hub.send(s"${greeting.getOrElse("hello")}, $name") *> echoLoop("ws7-greet", hub)).orDie
    }

  override def returns(): WebSocket[Nothing, String, String] =
    WebSocket.succeed { hub =>
      hub.send("bye").orDie *> ZIO.logInfo("ws8-returns.handler returning WITHOUT closing (the derivation must close 1000)")
    }

  override def bytes(): WebSocket[Nothing, Chunk[Byte], Chunk[Byte]] =
    WebSocket.succeed { hub =>
      hub.receiveStream.orDie.runForeach { bytes => ZIO.logInfo(s"ws9-bytes.received ${bytes.length} bytes -> echo reversed") *> hub.send(bytes.reverse).orDie }
    }

  override def fragments(): WebSocket[Nothing, String, UStream[String]] =
    WebSocket.succeed { hub =>
      hub.receive1.orDie.flatMap { message =>
        ZIO.logInfo(s"ws10-fragments.received '$message' -> sending one 3-part fragmented message") *>
          hub.send(ZStream("part-1|", "part-2|", "part-3")).orDie *>
          hub.close.orDie
      }
    }

}
