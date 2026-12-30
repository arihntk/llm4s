package org.llm4s.trace

import org.llm4s.error.{ ConfigurationError, UnknownError }
import org.llm4s.llmconnect.config.{ OpenTelemetryConfig, OtlpProtocol, TracingSettings }
import org.llm4s.trace.spi.TracingBackend
import org.llm4s.types.Result

/**
 * Registers [[OpenTelemetryTracing]] for `TracingMode.Named("opentelemetry")`
 * (`TRACING_MODE=opentelemetry`), and for its alias `otel`, which this backend declares:
 * core knows no alias.
 *
 * Declared in this module's `META-INF/services/org.llm4s.trace.spi.TracingBackend`,
 * so depending on `llm4s-observability-otel` is all it takes; `Tracing.fromSettings`
 * finds it by `ServiceLoader`. That replaced the `Class.forName` reflection core
 * used to load this module (#1133).
 *
 * A `class` rather than an `object` because `java.util.ServiceLoader`
 * instantiates it through a public no-arg constructor.
 */
final class OpenTelemetryTracingBackend extends TracingBackend:
  val mode: TracingMode = OpenTelemetryConfig.Mode

  /** `TRACING_MODE=otel` selects this backend too, and reads the same `llm4s.tracing.opentelemetry` block. */
  override val aliases: Set[String] = Set("otel")

  /**
   * Builds the tracer from `settings.extras`, the `llm4s.tracing.opentelemetry` block
   * this module's `reference.conf` binds to `OTEL_*`. An SDK that cannot start is
   * reported as an error here, rather than as a tracer whose every call fails.
   * An unreachable collector is not such a failure: OTLP export is asynchronous,
   * so it surfaces only in the exporter's own logs.
   *
   * A `protocol` the module does not know is a [[ConfigurationError]] naming the key and the values it accepts, so a
   * mistyped one fails the setup instead of exporting over gRPC as if nothing were wrong (#4573).
   */
  def create(settings: TracingSettings): Result[Tracing] =
    val configured = settings.extras.get(OpenTelemetryConfig.PROTOCOL_KEY).map(_.trim).filter(_.nonEmpty)
    configured match
      case Some(value) if OtlpProtocol.parse(value).isEmpty =>
        Left(
          ConfigurationError(
            s"""llm4s.tracing.opentelemetry.protocol is "$value"; accepted values are ${OtlpProtocol.Accepted}""",
            Seq(s"llm4s.tracing.opentelemetry.${OpenTelemetryConfig.PROTOCOL_KEY}")
          )
        )
      case _ =>
        val tracing = OpenTelemetryTracing.from(OpenTelemetryConfig.fromExtras(settings.extras))
        tracing.initializationFailure match
          case Some(error) => Left(UnknownError(s"OpenTelemetry tracing failed to initialise: $error", error))
          case None        => Right(tracing)
