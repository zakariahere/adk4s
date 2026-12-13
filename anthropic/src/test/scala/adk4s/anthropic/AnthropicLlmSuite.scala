/*
 * Copyright 2026 adk4s contributors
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

package adk4s.anthropic

import adk4s.agents.{LlmAgent, RunConfig, StreamingMode}
import adk4s.runner.InMemoryRunner
import adk4s.tools.FunctionTool
import adk4s.types.{Content => AdkContent, Schema}
import anthropic4s._
import anthropic4s.testkit.{Replies => ClaudeReplies, ScriptedModel}
import cats.effect.IO
import io.circe.syntax._
import io.circe.{Json, JsonObject}
import munit.CatsEffectSuite

class AnthropicLlmSuite extends CatsEffectSuite {

  private val weather = FunctionTool.raw(
    "get_weather",
    "Returns the weather in a city.",
    Schema.obj("city" -> Schema.string("The city"))("city")
  )((args, _) =>
    IO.pure(JsonObject("forecast" -> s"Sunny in ${args("city").flatMap(_.asString).getOrElse("?")}".asJson))
  )

  private def run(agent: LlmAgent, text: String, config: RunConfig = RunConfig.default) =
    for {
      runner  <- InMemoryRunner(agent)
      session <- runner.sessionService.createSession(runner.appName, "u")
      events  <- runner.runAsync("u", session.id, AdkContent.user(text), config).compile.toList
    } yield events

  test("a tool loop through Claude: tool_use becomes a function call, the response goes back as tool_result") {
    for {
      model <- ScriptedModel.of[IO](
        ClaudeReplies.toolUse("get_weather", Json.obj("city" -> "Paris".asJson), id = "toolu_1"),
        ClaudeReplies.text("Sunny in Paris today.")
      )
      claude = AnthropicLlm(model, Model.ClaudeOpus5_5)
      events <- run(
        LlmAgent("weather", model = Some(claude), instruction = "Be brief.", tools = List(weather)),
        "Paris?"
      )
      sent <- model.requests
    } yield {
      assertEquals(events.head.functionCalls.map(_.id), List(Some("toolu_1")))
      assertEquals(events.last.text, "Sunny in Paris today.")
      assertEquals(sent.head.model, Model.ClaudeOpus5_5)
      assert(sent.head.tools.exists(_.name == "get_weather"))
      assert(sent.head.system.exists {
        case SystemPrompt.Text(s) => s.startsWith("Be brief.")
        case _                    => false
      })
      val last = sent(1).messages.last
      assertEquals(last.role, Role.User)
      assert(last.content.blocks.exists {
        case r: ContentBlock.ToolResult => r.toolUseId == "toolu_1" && r.text.contains("Sunny in Paris")
        case _                          => false
      })
      assertEquals(sent(1).messages.toList.map(_.role), List(Role.User, Role.Assistant, Role.User))
    }
  }

  test("streaming yields partial text chunks then the complete reply") {
    for {
      model  <- ScriptedModel.of[IO](ClaudeReplies.text("Hello there"))
      events <- run(
        LlmAgent("s", model = Some(AnthropicLlm(model, Model.ClaudeHaiku5_5))),
        "hi",
        RunConfig(streamingMode = StreamingMode.Sse)
      )
    } yield {
      assert(events.exists(_.isPartial))
      assertEquals(events.last.text, "Hello there")
      assert(!events.last.isPartial)
    }
  }

  test("a refusal ends the turn with an error code") {
    for {
      model  <- ScriptedModel.of[IO](ClaudeReplies.stopped(StopReason.Refusal))
      events <- run(LlmAgent("r", model = Some(AnthropicLlm(model, Model.ClaudeOpus5_5))), "hi")
    } yield {
      assertEquals(events.map(_.errorCode), List(Some("refusal")))
      assert(events.head.isFinalResponse)
    }
  }
}
