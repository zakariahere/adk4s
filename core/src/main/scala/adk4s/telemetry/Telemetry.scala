/*
 * Copyright 2026 adk4s contributors
 * Portions ported from ADK for Java (https://github.com/google/adk-java),
 * Copyright 2025 Google LLC.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package adk4s.telemetry

import adk4s.agents.InvocationContext
import adk4s.events.Event
import adk4s.models.{LlmRequest, LlmResponse}
import adk4s.tools.BaseTool
import adk4s.types.{Content, FunctionCall, Part, UsageMetadata}
import cats.effect.Resource.ExitCase
import cats.effect.kernel.Outcome
import cats.effect.{Clock, IO, Ref, Resource}
import cats.syntax.all._
import cats.~>
import fs2.Stream
import io.circe.syntax._
import io.circe.{Json, JsonObject}
import org.typelevel.otel4s.Attribute
import org.typelevel.otel4s.metrics.{Histogram, MeterProvider}
import org.typelevel.otel4s.trace.{Span, SpanFinalizer, SpanOps, StatusCode, Tracer, TracerProvider}

import scala.concurrent.duration.FiniteDuration

/**
 * OpenTelemetry instrumentation of the runtime, through otel4s. Ported from `Tracing`, `Instrumentation` and `Metrics`.
 * It records these spans:
 *
 *   - `invocation`: one call to `Runner.runAsync`
 *   - `invoke_agent <agent>`: one agent's run, with its sub-agents' runs below it
 *   - `call_llm`: one model call, from the request to the complete response
 *   - `execute_tool <tool>`: one tool call
 *
 * It also records the histograms `gen_ai.agent.invocation.duration` and `gen_ai.tool.execution.duration`, in
 * milliseconds. Span and attribute names are upstream's: the OpenTelemetry GenAI conventions, plus
 * `gcp.vertex.agent.*`, so tools that read ADK traces read these too.
 *
 * Prompts, replies, tool arguments and tool results are recorded only when `captureContent` is true. By default it
 * follows `ADK_CAPTURE_MESSAGE_CONTENT_IN_SPANS`, as upstream. Turn it on for demos, not for real user data.
 */
final class Telemetry private (
    val tracer: Tracer[IO],
    agentDuration: Histogram[IO, Double],
    toolDuration: Histogram[IO, Double],
    val captureContent: Boolean
) {
  import Telemetry._

  /** Runs `events` in an `invocation` span. `f` gets the span, to add attributes once they are known. */
  def invocation[A](f: Span[IO] => Stream[IO, A]): Stream[IO, A] =
    Stream.resource(open("invocation", Nil)).flatMap(res => f(res.span).translate(res.trace))

  /** Attributes of an invocation, once the runner has prepared it. */
  def invocationAttributes(ctx: InvocationContext): List[Attribute[_]] =
    List(Attribute(InvocationId, ctx.invocationId), Attribute(SessionId, ctx.sessionId))

  /** Runs `ctx.agent`'s events in an `invoke_agent` span, and records how long the agent ran. */
  def invokeAgent(ctx: InvocationContext)(events: Stream[IO, Event]): Stream[IO, Event] = {
    val agent      = ctx.agent
    val attributes = List[Attribute[_]](
      Attribute(OperationName, "invoke_agent"),
      Attribute(AgentName, agent.name),
      Attribute(AgentDescription, agent.description),
      Attribute(ConversationId, ctx.sessionId),
      Attribute(InvocationId, ctx.invocationId)
    )
    Stream.eval(Clock[IO].monotonic).flatMap { started =>
      Stream
        .resource(open(s"invoke_agent ${agent.name}", attributes))
        .flatMap(res => events.translate(res.trace))
        .onFinalizeCase(exit =>
          record(agentDuration, started, List(Attribute(AgentName, agent.name)) ++ errorType(exit))
        )
    }
  }

  /**
   * Runs a model call in a `call_llm` span. The span ends at the first complete response, before the flow runs the
   * tools it asks for, or when the stream ends without one.
   */
  def callLlm(ctx: InvocationContext, request: LlmRequest, eventId: String)(
      responses: Stream[IO, LlmResponse]
  ): Stream[IO, LlmResponse] =
    Stream
      .eval(tracer.spanBuilder("call_llm").addAttributes(requestAttributes(ctx, request, eventId)).build.startUnmanaged)
      .flatMap { span =>
        Stream.eval(Ref.of[IO, Boolean](false)).flatMap { ended =>
          def end(last: Option[LlmResponse], error: Option[Throwable]): IO[Unit] =
            ended.getAndSet(true).flatMap { done =>
              IO.unlessA(done) {
                val attributes =
                  last.fold(List[Attribute[_]](Attribute(LlmResponseKey, "{}")))(responseAttributes(request, _))
                span.addAttributes(attributes) *> error.traverse_(failed(span, _)) *> span.end
              }
            }
          val inSpan = new (IO ~> IO) { def apply[A](fa: IO[A]): IO[A] = tracer.childScope(span.context)(fa) }
          responses
            .translate(inSpan)
            .evalTap(r => IO.unlessA(r.partial.contains(true))(end(Some(r), None)))
            .onFinalizeCase {
              case ExitCase.Errored(e) => end(None, Some(e))
              case _                   => end(None, None)
            }
        }
      }

  /** Runs a tool call in an `execute_tool` span, and records how long it took. */
  def executeTool[A](ctx: InvocationContext, tool: BaseTool, call: FunctionCall)(response: A => Option[JsonObject])(
      run: IO[A]
  ): IO[A] = {
    val toolType = Option(tool.getClass.getSimpleName).filter(n => n.nonEmpty && !n.contains("$")).getOrElse("BaseTool")
    val attributes = List[Attribute[_]](
      Attribute(OperationName, "execute_tool"),
      Attribute(AgentName, ctx.agent.name),
      Attribute(ToolName, tool.name),
      Attribute(ToolDescription, tool.description),
      Attribute(ToolType, toolType),
      Attribute(ToolCallId, call.id.getOrElse("<not specified>")),
      Attribute(ToolCallArgs, content(Json.fromJsonObject(call.args))),
      // Empty, as upstream, for trace viewers that expect them on every span.
      Attribute(LlmRequestKey, "{}"),
      Attribute(LlmResponseKey, "{}")
    )
    Clock[IO].monotonic.flatMap { started =>
      open(s"execute_tool ${tool.name}", attributes)
        .use { res =>
          res.trace(run).flatTap { a =>
            val json = response(a).fold(Json.obj())(Json.fromJsonObject)
            res.span.addAttribute(Attribute(ToolResponse, content(json)))
          }
        }
        .guaranteeCase { outcome =>
          val error = outcome match {
            case Outcome.Errored(e) => List(Attribute(ErrorType, errorTypeOf(e)))
            case _                  => Nil
          }
          record(
            toolDuration,
            started,
            List[Attribute[_]](Attribute(ToolName, tool.name), Attribute(AgentName, ctx.agent.name)) ++ error
          )
        }
    }
  }

  private def open(name: String, attributes: List[Attribute[_]]): Resource[IO, SpanOps.Res[IO]] =
    for {
      res <- tracer
        .spanBuilder(name)
        .addAttributes(attributes)
        .withFinalizationStrategy(SpanFinalizer.Strategy.empty)
        .build
        .resource
      // Acquired after the span, so released before it ends: the span can still record the failure.
      _ <- Resource.makeCase(IO.unit) {
        case (_, ExitCase.Errored(e)) => failed(res.span, e)
        case _                        => IO.unit
      }
    } yield res

  /**
   * Marks `span` as failed. As upstream, the exception and its message, which can hold user data, are recorded only
   * when content is captured; otherwise the status names the error's type.
   */
  private def failed(span: Span[IO], error: Throwable): IO[Unit] = {
    val tpe = errorTypeOf(error)
    span.addAttribute(Attribute(ErrorType, tpe)) *> {
      if (captureContent)
        span.recordException(error) *> span.setStatus(
          StatusCode.Error,
          s"$tpe: ${Option(error.getMessage).getOrElse("")}"
        )
      else span.setStatus(StatusCode.Error, tpe)
    }
  }

  private def record(
      histogram: Histogram[IO, Double],
      started: FiniteDuration,
      attributes: List[Attribute[_]]
  ): IO[Unit] =
    Clock[IO].monotonic.flatMap(now => histogram.record((now - started).toNanos / 1e6, attributes))

  private def errorType(exit: ExitCase): List[Attribute[_]] = exit match {
    case ExitCase.Errored(e) => List(Attribute(ErrorType, errorTypeOf(e)))
    case _                   => Nil
  }

  private def content(json: Json): String = if (captureContent) json.noSpaces else "{}"

  private def requestAttributes(ctx: InvocationContext, request: LlmRequest, eventId: String): List[Attribute[_]] =
    List[Attribute[_]](
      Attribute(System, ScopeName),
      Attribute(OperationName, "call_llm"),
      Attribute(InvocationId, ctx.invocationId),
      Attribute(SessionId, ctx.sessionId),
      Attribute(EventId, eventId),
      Attribute(LlmRequestKey, content(requestJson(request)))
    ) ++
      request.model.map(Attribute(RequestModel, _)) ++
      request.config.topP.map(Attribute(RequestTopP, _)) ++
      request.config.maxOutputTokens.map(t => Attribute(RequestMaxTokens, t.toLong))

  private def responseAttributes(request: LlmRequest, response: LlmResponse): List[Attribute[_]] =
    List[Attribute[_]](Attribute(LlmResponseKey, content(responseJson(response)))) ++
      response.modelVersion.orElse(request.model).map(Attribute(ResponseModel, _)) ++
      response.finishReason.map(r => Attribute(ResponseFinishReasons, Seq(r))) ++
      response.usageMetadata.toList.flatMap(usageAttributes)

  /** Token counts as the GenAI conventions name them: output tokens include reasoning tokens. */
  private def usageAttributes(usage: UsageMetadata): List[Attribute[_]] =
    usage.promptTokenCount.map(t => Attribute(UsageInputTokens, t.toLong)).toList ++
      (if (usage.candidatesTokenCount.isDefined || usage.thoughtsTokenCount.isDefined)
         List(
           Attribute(
             UsageOutputTokens,
             (usage.candidatesTokenCount.getOrElse(0) + usage.thoughtsTokenCount.getOrElse(0)).toLong
           )
         )
       else Nil) ++
      usage.thoughtsTokenCount.map(t => Attribute(UsageReasoningTokens, t.toLong)) ++
      usage.cachedContentTokenCount.map(t => Attribute(UsageCacheReadTokens, t.toLong))
}

object Telemetry {

  /** The instrumentation scope, as upstream. */
  val ScopeName = "gcp.vertex.agent"

  /** Records nothing. The default. */
  val noop: Telemetry =
    new Telemetry(Tracer.noop[IO], Histogram.noop[IO, Double], Histogram.noop[IO, Double], captureContent = false)

  /** Whether `ADK_CAPTURE_MESSAGE_CONTENT_IN_SPANS` is `true`. */
  def captureContentFromEnv: Boolean =
    sys.env.get("ADK_CAPTURE_MESSAGE_CONTENT_IN_SPANS").exists(_.equalsIgnoreCase("true"))

  /** Instrumentation that records to the given providers, e.g. those of `OtelJava`. */
  def create(
      tracerProvider: TracerProvider[IO],
      meterProvider: MeterProvider[IO] = MeterProvider.noop[IO],
      captureContent: Boolean = captureContentFromEnv
  ): IO[Telemetry] =
    for {
      tracer <- tracerProvider.tracer(ScopeName).get
      meter  <- meterProvider.meter(ScopeName).get
      agent  <- meter
        .histogram[Double]("gen_ai.agent.invocation.duration")
        .withUnit("ms")
        .withDescription("Time an agent took to run")
        .create
      tool <- meter
        .histogram[Double]("gen_ai.tool.execution.duration")
        .withUnit("ms")
        .withDescription("Time a tool took to run")
        .create
    } yield new Telemetry(tracer, agent, tool, captureContent)

  val ErrorType             = "error.type"
  val OperationName         = "gen_ai.operation.name"
  val System                = "gen_ai.system"
  val AgentName             = "gen_ai.agent.name"
  val AgentDescription      = "gen_ai.agent.description"
  val ConversationId        = "gen_ai.conversation.id"
  val ToolName              = "gen_ai.tool.name"
  val ToolDescription       = "gen_ai.tool.description"
  val ToolType              = "gen_ai.tool.type"
  val ToolCallId            = "gen_ai.tool_call.id"
  val RequestModel          = "gen_ai.request.model"
  val RequestTopP           = "gen_ai.request.top_p"
  val RequestMaxTokens      = "gen_ai.request.max_tokens"
  val ResponseModel         = "gen_ai.response.model"
  val ResponseFinishReasons = "gen_ai.response.finish_reasons"
  val UsageInputTokens      = "gen_ai.usage.input_tokens"
  val UsageOutputTokens     = "gen_ai.usage.output_tokens"
  val UsageReasoningTokens  = "gen_ai.usage.reasoning.output_tokens"
  val UsageCacheReadTokens  = "gen_ai.usage.cache_read.input_tokens"
  val InvocationId          = "gcp.vertex.agent.invocation_id"
  val SessionId             = "gcp.vertex.agent.session_id"
  val EventId               = "gcp.vertex.agent.event_id"
  val ToolCallArgs          = "gcp.vertex.agent.tool_call_args"
  val ToolResponse          = "gcp.vertex.agent.tool_response"
  val LlmRequestKey         = "gcp.vertex.agent.llm_request"
  val LlmResponseKey        = "gcp.vertex.agent.llm_response"

  private def errorTypeOf(error: Throwable): String = error.getClass.getName

  // Trace views of the content model. Inline data is left out, as upstream.

  private def partJson(p: Part): Json =
    Json.fromJsonObject(
      JsonObject.fromIterable(
        p.text.map(t => "text" -> t.asJson).toList ++
          p.thought.map(t => "thought" -> t.asJson) ++
          p.functionCall.map { c =>
            "function_call" -> Json
              .obj("id" -> c.id.asJson, "name" -> c.name.asJson, "args" -> Json.fromJsonObject(c.args))
          } ++
          p.functionResponse.map { r =>
            "function_response" -> Json.obj(
              "id"       -> r.id.asJson,
              "name"     -> r.name.asJson,
              "response" -> Json.fromJsonObject(r.response)
            )
          } ++
          p.fileData.map(f => "file_data" -> Json.obj("file_uri" -> f.fileUri.asJson, "mime_type" -> f.mimeType.asJson))
      )
    )

  private def contentJson(c: Content): Json =
    Json.obj("role" -> c.role.asJson, "parts" -> Json.fromValues(c.parts.filter(_.inlineData.isEmpty).map(partJson)))

  private def requestJson(r: LlmRequest): Json = {
    val c = r.config
    Json.obj(
      "model"  -> r.model.asJson,
      "config" -> Json
        .obj(
          "system_instruction" -> c.systemInstruction.asJson,
          "temperature"        -> c.temperature.asJson,
          "top_p"              -> c.topP.asJson,
          "max_output_tokens"  -> c.maxOutputTokens.asJson,
          "tools"              -> r.tools.keys.toList.sorted.asJson
        )
        .dropNullValues,
      "contents" -> Json.fromValues(r.contents.map(contentJson))
    )
  }

  private def responseJson(r: LlmResponse): Json =
    Json
      .obj(
        "content"        -> r.content.fold(Json.Null)(contentJson),
        "finish_reason"  -> r.finishReason.asJson,
        "error_code"     -> r.errorCode.asJson,
        "error_message"  -> r.errorMessage.asJson,
        "model_version"  -> r.modelVersion.asJson,
        "usage_metadata" -> r.usageMetadata.fold(Json.Null) { u =>
          Json
            .obj(
              "prompt_token_count"     -> u.promptTokenCount.asJson,
              "candidates_token_count" -> u.candidatesTokenCount.asJson,
              "total_token_count"      -> u.totalTokenCount.asJson
            )
            .dropNullValues
        }
      )
      .dropNullValues
}
