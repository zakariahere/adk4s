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

package adk4s

import adk4s.agents._
import adk4s.runner.InMemoryRunner
import adk4s.telemetry.Telemetry
import adk4s.testkit.{Replies, ScriptedLlm}
import adk4s.tools.{AgentTool, FunctionTool}
import adk4s.types._
import cats.effect.{IO, Ref}
import io.circe.syntax._
import io.circe.JsonObject
import io.opentelemetry.api.common.AttributeKey
import io.opentelemetry.api.trace.StatusCode
import io.opentelemetry.sdk.trace.data.SpanData
import munit.CatsEffectSuite
import org.typelevel.otel4s.oteljava.testkit.OtelJavaTestkit

import scala.jdk.CollectionConverters._

/** The spans of a finished run, by name, with helpers to walk the tree. */
final case class Trace(spans: List[SpanData]) {
  def named(name: String): List[SpanData] = spans.filter(_.getName == name)
  def one(name: String): SpanData         = named(name) match {
    case List(s) => s
    case other   => throw new AssertionError(s"expected one span '$name', got ${other.size} in ${spans.map(_.getName)}")
  }
  def parentOf(span: SpanData): Option[SpanData] = spans.find(_.getSpanId == span.getParentSpanId)
  def parentName(name: String): Option[String]   = parentOf(one(name)).map(_.getName)
}

class TelemetrySuite extends CatsEffectSuite {
  private def attr(span: SpanData, key: String): Option[String] =
    Option(span.getAttributes.get(AttributeKey.stringKey(key)))

  /** Runs `agent` on `message` with telemetry recorded in memory, and returns the spans and the testkit. */
  private def traced(agent: BaseAgent, message: String, captureContent: Boolean = false)(
      check: (Trace, OtelJavaTestkit[IO]) => IO[Unit]
  ): IO[Unit] =
    OtelJavaTestkit.inMemory[IO]().use { kit =>
      for {
        telemetry <- Telemetry.create(kit.tracerProvider, kit.meterProvider, captureContent)
        runner    <- InMemoryRunner(agent, appName = "test-app", telemetry = telemetry)
        session   <- runner.sessionService.createSession("test-app", "u")
        _         <- runner.runAsync("u", session.id, Content.user(message)).compile.drain.attempt
        spans     <- kit.finishedSpans
        _         <- check(Trace(spans), kit)
      } yield ()
    }

  private def weather(calls: Ref[IO, List[String]]): FunctionTool = Fixtures.weatherTool(calls)

  test("a run is one trace: invocation > invoke_agent > call_llm and execute_tool, with transfers nested") {
    for {
      calls    <- Ref.of[IO, List[String]](Nil)
      rootLlm  <- ScriptedLlm.of(Replies.transfer("helper"))
      childLlm <- ScriptedLlm.of(
        Replies.call("get_weather", JsonObject("city" -> "Lisbon".asJson), Some("c1")),
        Replies.text("Sunny.")
      )
      helper = LlmAgent(
        "helper",
        model = Some(childLlm),
        description = "Knows the weather",
        tools = List(weather(calls))
      )
      root = LlmAgent("root", model = Some(rootLlm), subAgents = List(helper))
      _ <- traced(root, "Weather in Lisbon?") { (trace, _) =>
        IO {
          assertEquals(trace.spans.map(_.getTraceId).distinct.size, 1)
          val invocation = trace.one("invocation")
          assert(attr(invocation, Telemetry.InvocationId).exists(_.startsWith("e-")))
          assertEquals(trace.parentName("invoke_agent root"), Some("invocation"))
          // The transfer runs the helper inside root's run.
          assertEquals(trace.parentName("invoke_agent helper"), Some("invoke_agent root"))
          assertEquals(trace.parentName("execute_tool transfer_to_agent"), Some("invoke_agent root"))
          // Tools run after the model call, beside it rather than inside it.
          assertEquals(trace.parentName("execute_tool get_weather"), Some("invoke_agent helper"))
          assertEquals(
            trace.named("call_llm").flatMap(trace.parentOf).map(_.getName).sorted,
            List("invoke_agent helper", "invoke_agent helper", "invoke_agent root")
          )

          val agent = trace.one("invoke_agent helper")
          assertEquals(attr(agent, Telemetry.OperationName), Some("invoke_agent"))
          assertEquals(attr(agent, Telemetry.AgentDescription), Some("Knows the weather"))
          val tool = trace.one("execute_tool get_weather")
          assertEquals(attr(tool, Telemetry.ToolCallId), Some("c1"))
          assertEquals(attr(tool, Telemetry.ToolType), Some("FunctionTool"))
          val llm = trace.named("call_llm").head
          assertEquals(attr(llm, Telemetry.RequestModel), Some("scripted-model"))
          // No content unless asked for.
          assertEquals(attr(tool, Telemetry.ToolCallArgs), Some("{}"))
          assertEquals(attr(tool, Telemetry.ToolResponse), Some("{}"))
          assertEquals(attr(llm, Telemetry.LlmRequestKey), Some("{}"))
        }
      }
    } yield ()
  }

  test("with captureContent, spans carry the request, the reply, the tool's arguments and its result") {
    for {
      calls <- Ref.of[IO, List[String]](Nil)
      llm   <- ScriptedLlm.of(Replies.call("get_weather", JsonObject("city" -> "Oslo".asJson)), Replies.text("Cold."))
      agent = LlmAgent("solo", model = Some(llm), instruction = "Be brief.", tools = List(weather(calls)))
      _ <- traced(agent, "Weather in Oslo?", captureContent = true) { (trace, _) =>
        IO {
          val tool = trace.one("execute_tool get_weather")
          assertEquals(attr(tool, Telemetry.ToolCallArgs), Some("""{"city":"Oslo"}"""))
          assertEquals(attr(tool, Telemetry.ToolResponse), Some("""{"forecast":"Sunny in Oslo"}"""))
          val first   = trace.named("call_llm").minBy(_.getStartEpochNanos)
          val request = attr(first, Telemetry.LlmRequestKey).getOrElse("")
          assert(request.contains("Weather in Oslo?") && request.contains("Be brief."), request)
          assert(attr(first, Telemetry.LlmResponseKey).exists(_.contains("get_weather")))
        }
      }
    } yield ()
  }

  test("parallel branches are children of the parallel agent's span") {
    for {
      llmA <- ScriptedLlm.of(Replies.text("A"))
      llmB <- ScriptedLlm.of(Replies.text("B"))
      fanout = ParallelAgent("fanout", List(LlmAgent("a", model = Some(llmA)), LlmAgent("b", model = Some(llmB))))
      _ <- traced(fanout, "go") { (trace, _) =>
        IO {
          assertEquals(trace.parentName("invoke_agent a"), Some("invoke_agent fanout"))
          assertEquals(trace.parentName("invoke_agent b"), Some("invoke_agent fanout"))
          assertEquals(
            trace.named("call_llm").flatMap(trace.parentOf).map(_.getName).toSet,
            Set("invoke_agent a", "invoke_agent b")
          )
        }
      }
    } yield ()
  }

  test("an agent used as a tool runs its own invocation under the tool's span") {
    for {
      innerLlm <- ScriptedLlm.of(Replies.text("A tagline."))
      outerLlm <- ScriptedLlm.of(
        Replies.call("writer", JsonObject("request" -> "Lisbon".asJson)),
        Replies.text("Done.")
      )
      writer = LlmAgent("writer", model = Some(innerLlm), description = "Writes taglines")
      desk   = LlmAgent("desk", model = Some(outerLlm), tools = List(AgentTool(writer)))
      _ <- traced(desk, "Tagline please") { (trace, _) =>
        IO {
          assertEquals(trace.spans.map(_.getTraceId).distinct.size, 1)
          val inner = trace.named("invocation").find(s => trace.parentOf(s).exists(_.getName == "execute_tool writer"))
          assert(inner.isDefined, trace.spans.map(s => s.getName -> trace.parentOf(s).map(_.getName)).toString)
          assertEquals(trace.parentName("invoke_agent writer"), inner.map(_.getName))
        }
      }
    } yield ()
  }

  test("a failing tool marks its span and the durations name the error") {
    val boom = FunctionTool.raw("explode", "Fails.", Schema.empty)((_, _) =>
      IO.raiseError(new IllegalStateException("secret detail"))
    )
    for {
      llm <- ScriptedLlm.of(Replies.call("explode"))
      agent = LlmAgent("fragile", model = Some(llm), tools = List(boom))
      _ <- traced(agent, "go") { (trace, kit) =>
        kit.collectMetrics.map { metrics =>
          val tool = trace.one("execute_tool explode")
          assertEquals(tool.getStatus.getStatusCode, StatusCode.ERROR)
          assertEquals(attr(tool, Telemetry.ErrorType), Some("java.lang.IllegalStateException"))
          // Without content capture the message, which may hold user data, stays out.
          assert(!tool.getStatus.getDescription.contains("secret"), tool.getStatus.getDescription)
          assert(tool.getEvents.asScala.isEmpty)
          assertEquals(trace.one("invoke_agent fragile").getStatus.getStatusCode, StatusCode.ERROR)

          val names = metrics.map(_.getName).toSet
          assert(names.contains("gen_ai.tool.execution.duration"), names.toString)
          assert(names.contains("gen_ai.agent.invocation.duration"), names.toString)
        }
      }
    } yield ()
  }

  test("without a Telemetry, the runtime records nothing and runs as before") {
    for {
      llm <- ScriptedLlm.of(Replies.text("hi"))
      h   <- Harness(LlmAgent("plain", model = Some(llm)))
      out <- h.send("hello")
    } yield assertEquals(out.map(_.text), List("hi"))
  }
}
