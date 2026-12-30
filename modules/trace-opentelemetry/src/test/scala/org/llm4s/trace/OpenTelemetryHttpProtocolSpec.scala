package org.llm4s.trace

import com.sun.net.httpserver.HttpServer
import org.llm4s.llmconnect.config.OtlpProtocol
import org.llm4s.llmconnect.model.{ AssistantMessage, UsageSummary, UserMessage }
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.net.InetSocketAddress
import scala.collection.mutable
import scala.jdk.CollectionConverters.*

/**
 * `protocol = "http/protobuf"` exports spans over OTLP/HTTP (#4573): a `POST` to the configured traces URL, with a
 * protobuf body and the configured headers, where the default keeps the gRPC exporter. Nothing leaves the machine.
 */
class OpenTelemetryHttpProtocolSpec extends AnyFlatSpec with Matchers with BeforeAndAfterAll {

  final private case class Received(method: String, path: String, headers: Map[String, String], bytes: Int)

  private val received = mutable.Buffer.empty[Received]

  private val server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0)
  server.createContext(
    "/",
    exchange => {
      val bytes = exchange.getRequestBody.readAllBytes().length
      val headers = exchange.getRequestHeaders.asScala.map { case (k, v) =>
        k.toLowerCase -> v.asScala.mkString(",")
      }.toMap
      received.synchronized(
        received += Received(exchange.getRequestMethod, exchange.getRequestURI.getPath, headers, bytes)
      )
      exchange.getResponseHeaders.add("Content-Type", "application/x-protobuf")
      exchange.sendResponseHeaders(200, -1)
      exchange.close()
    }
  )

  override def beforeAll(): Unit = server.start()
  override def afterAll(): Unit  = server.stop(0)

  private def base = s"http://127.0.0.1:${server.getAddress.getPort}"

  private val run = TraceEvent.AgentRunEnded(
    "thread-http",
    "run-http",
    "assistant",
    TraceEvent.RunStatus.Completed,
    Seq(UserMessage("hi"), AssistantMessage("hello")),
    UsageSummary(),
    userId = Some("user-http")
  )

  "OpenTelemetryTracing with http/protobuf" should "POST the spans to the configured URL as a protobuf body" in {
    received.synchronized(received.clear())

    val tracing = new OpenTelemetryTracing(
      serviceName = "http-spec",
      endpoint = s"$base/v1/traces",
      headers = Map("Authorization" -> "Bearer wire"),
      protocol = OtlpProtocol.HttpProtobuf
    )
    tracing.traceEvent(run) shouldBe Right(())
    tracing.close()

    val request = received.synchronized(received.toList) match {
      case only :: Nil => only
      case other       => fail(s"expected one request, got ${other.size}")
    }
    request.method shouldBe "POST"
    request.path shouldBe "/v1/traces"
    request.headers("content-type") shouldBe "application/x-protobuf"
    request.headers("authorization") shouldBe "Bearer wire"
    request.bytes should be > 0
  }
}
