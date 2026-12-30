package org.llm4s.llmconnect.config

import com.typesafe.config.ConfigUtil
import org.llm4s.annotation.Experimental
import org.llm4s.trace.TracingMode

import scala.jdk.CollectionConverters.*
import scala.util.Try

/**
 * The protocol spans are exported with: OTLP over gRPC, or OTLP over HTTP with a protobuf body.
 *
 * `http/protobuf` is the choice the OpenTelemetry spec names `OTEL_EXPORTER_OTLP_PROTOCOL = http/protobuf`. Its
 * endpoint is the full URL of the traces path - `http://localhost:4318/v1/traces` - where the gRPC one is a host and
 * port (#4573).
 */
@Experimental
enum OtlpProtocol(val name: String) {
  case Grpc         extends OtlpProtocol("grpc")
  case HttpProtobuf extends OtlpProtocol("http/protobuf")
}

object OtlpProtocol {

  /** The protocol used when the block names none. */
  val Default: OtlpProtocol = Grpc

  /** The values `protocol` accepts, as the error message that refuses another names them. */
  val Accepted: String = "grpc, http/protobuf"

  /** The protocol `value` names, trimmed and whatever its case; `None` when it names neither. */
  def parse(value: String): Option[OtlpProtocol] =
    value.trim.toLowerCase(java.util.Locale.ROOT) match {
      case "grpc"          => Some(Grpc)
      case "http/protobuf" => Some(HttpProtobuf)
      case _               => None
    }
}

/**
 * Connection settings for an OpenTelemetry collector.
 *
 * Spans are exported to `endpoint` over OTLP, by gRPC unless `protocol` says `http/protobuf`. Read from the
 * `llm4s.tracing.opentelemetry` block, which this module's `reference.conf` binds to
 * `OTEL_SERVICE_NAME` and `OTEL_EXPORTER_OTLP_ENDPOINT`; with
 * `TRACING_MODE=opentelemetry` (or `otel`) that block reaches the backend as
 * `TracingSettings.extras` ([[OpenTelemetryConfig.fromExtras]]).
 *
 * This lived in `llm4s-core` until slice 6 (#1133), as `TracingSettings.openTelemetry`.
 * The package is unchanged.
 *
 * @param serviceName logical service name attached to every span as `service.name`;
 *                    defaults to `"llm4s-agent"`
 * @param endpoint    collector address; a host and port for gRPC, the full traces URL for HTTP,
 *                    such as `"http://localhost:4318/v1/traces"`; defaults to `"http://localhost:4317"`
 * @param headers     additional HTTP headers sent with each OTLP export request
 *                    (e.g. authentication tokens for hosted collectors)
 * @param protocol    how spans reach the collector: `grpc` (the default) or `http/protobuf`;
 *                    see [[OtlpProtocol]]
 * @param captureContent record message content - prompts, completions, an agent's query, tool input and output - on
 *                    spans, redacted, as the GenAI conventions' `gen_ai.input.messages` / `gen_ai.output.messages`;
 *                    `false` by default, as the conventions recommend, since content often holds personal or
 *                    confidential data (#2275)
 */
case class OpenTelemetryConfig(
  serviceName: String = OpenTelemetryConfig.DEFAULT_SERVICE_NAME,
  endpoint: String = OpenTelemetryConfig.DEFAULT_ENDPOINT,
  headers: Map[String, String] = Map.empty,
  captureContent: Boolean = false,
  protocol: OtlpProtocol = OtlpProtocol.Default
)

object OpenTelemetryConfig {

  /** The mode OpenTelemetry is registered under: `TRACING_MODE=opentelemetry` (or `otel`). */
  val Mode: TracingMode = TracingMode.Named("opentelemetry")

  val DEFAULT_SERVICE_NAME = "llm4s-agent"

  val DEFAULT_ENDPOINT = "http://localhost:4317"

  /** The key in the block that names the protocol, under `llm4s.tracing.opentelemetry`. */
  val PROTOCOL_KEY = "protocol"

  /**
   * Builds the config from the `llm4s.tracing.opentelemetry` block, as
   * `TracingSettings.extras` carries it: `serviceName`, `endpoint`, `captureContent`
   * (`true` turns it on), and one `headers.<name>` entry per header. Unset values take
   * the defaults.
   */
  def fromExtras(extras: Map[String, String]): OpenTelemetryConfig = {
    // An extras key is a HOCON path, quoted where a header name needs it
    // (`headers."X.Team"`), so it is split as one rather than on dots.
    val headers = extras.flatMap { case (key, value) =>
      Try(ConfigUtil.splitPath(key).asScala.toList).toOption match {
        case Some("headers" :: name :: Nil) => Some(name -> value)
        case _                              => None
      }
    }
    OpenTelemetryConfig(
      serviceName = extras.get("serviceName").getOrElse(DEFAULT_SERVICE_NAME),
      endpoint = extras.get("endpoint").getOrElse(DEFAULT_ENDPOINT),
      headers = headers,
      captureContent = extras.get("captureContent").exists(_.trim.equalsIgnoreCase("true")),
      protocol = extras.get(PROTOCOL_KEY).flatMap(OtlpProtocol.parse).getOrElse(OtlpProtocol.Default)
    )
  }
}
