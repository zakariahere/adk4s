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
import adk4s.events.Event
import adk4s.models.{LlmRequest, LlmResponse}
import adk4s.plugins.BasePlugin
import adk4s.testkit.{Replies, ScriptedLlm}
import adk4s.tools.{BaseTool, FunctionTool, ToolContext}
import adk4s.types._
import cats.effect.{IO, Ref}
import io.circe.syntax._
import io.circe.{Json, JsonObject}
import munit.CatsEffectSuite

class CallbacksSuite extends CatsEffectSuite {

  private val failing = FunctionTool.raw("flaky", "Fails.")((_, _) => IO.raiseError(new RuntimeException("db down")))

  test("a before-agent callback that returns content skips the agent") {
    for {
      llm <- ScriptedLlm.of()
      agent = LlmAgent("a", model = Some(llm), beforeAgentCallbacks = List(_ => IO.pure(Some(Content.model("closed")))))
      h      <- Harness(agent)
      events <- h.send("hi")
      sent   <- llm.requests
    } yield {
      assertEquals(events.map(_.text), List("closed"))
      assertEquals(sent.size, 0)
    }
  }

  test("a skipped sub-agent does not stop the rest of a sequence") {
    for {
      llm <- ScriptedLlm.of(Replies.text("second ran"))
      first = LlmAgent(
        "first",
        model = Some(llm),
        beforeAgentCallbacks = List(_ => IO.pure(Some(Content.model("skipped"))))
      )
      second = LlmAgent("second", model = Some(llm))
      h      <- Harness(SequentialAgent("seq", List(first, second)))
      events <- h.send("hi")
    } yield assertEquals(events.map(_.text), List("skipped", "second ran"))
  }

  test("callback state writes are persisted in their own event") {
    for {
      llm <- ScriptedLlm.of(Replies.text("ok"))
      agent = LlmAgent("a", model = Some(llm), beforeAgentCallbacks = List(cb => cb.state.set("seen", true).as(None)))
      h  <- Harness(agent)
      ev <- h.send("hi")
      s  <- h.session
    } yield {
      assertEquals(ev.size, 2)
      assertEquals(s.state.get("seen"), Some(Json.True))
    }
  }

  test("before-model callbacks can change the request or answer instead of the model") {
    val addRule: Callbacks.BeforeModel = (_, r) => ModelCall.proceed(r.appendInstruction("RULE"))
    val cached: Callbacks.BeforeModel  = (_, r) =>
      if (r.contents.lastOption.exists(_.text == "cached?")) ModelCall.respond(LlmResponse.text("from cache"))
      else ModelCall.proceed(r)
    for {
      llm  <- ScriptedLlm.of(Replies.text("from model"))
      h    <- Harness(LlmAgent("a", model = Some(llm), beforeModelCallbacks = List(addRule, cached)))
      e1   <- h.send("cached?")
      e2   <- h.send("fresh")
      sent <- llm.requests
    } yield {
      assertEquals(e1.map(_.text), List("from cache"))
      assertEquals(e2.map(_.text), List("from model"))
      assertEquals(sent.size, 1)
      assert(sent.head.config.systemInstruction.exists(_.endsWith("RULE")))
    }
  }

  test("after-model callbacks replace the response") {
    for {
      llm <- ScriptedLlm.of(Replies.text("raw"))
      agent = LlmAgent(
        "a",
        model = Some(llm),
        afterModelCallbacks = List((_, _) => IO.pure(Some(LlmResponse.text("redacted"))))
      )
      h  <- Harness(agent)
      ev <- h.send("hi")
    } yield assertEquals(ev.map(_.text), List("redacted"))
  }

  test("a failing tool fails the run, unless an on-tool-error callback answers") {
    val recover: Callbacks.OnToolError = (_, _, _, e) => IO.pure(Some(JsonObject("error" -> e.getMessage.asJson)))
    for {
      llm1 <- ScriptedLlm.of(Replies.call("flaky"))
      h1   <- Harness(LlmAgent("a", model = Some(llm1), tools = List(failing)))
      r1   <- h1.send("go").attempt
      llm2 <- ScriptedLlm.of(Replies.call("flaky"), Replies.text("The database is down."))
      h2   <- Harness(LlmAgent("a", model = Some(llm2), tools = List(failing), onToolErrorCallbacks = List(recover)))
      r2   <- h2.send("go")
    } yield {
      assertEquals(r1.left.map(_.getMessage), Left("db down"))
      assertEquals(r2(1).functionResponses.head.response("error"), Some("db down".asJson))
      assertEquals(r2.last.text, "The database is down.")
    }
  }

  test("before-tool callbacks short-circuit the tool; after-tool callbacks rewrite its result") {
    for {
      ran <- Ref.of[IO, Boolean](false)
      tool = FunctionTool.raw("t", "A tool.")((_, _) => ran.set(true).as(JsonObject("v" -> 1.asJson)))
      llm       <- ScriptedLlm.of(Replies.call("t"), Replies.text("a"), Replies.call("t"), Replies.text("b"))
      blockOnce <- Ref.of[IO, Boolean](true)
      before: Callbacks.BeforeTool = (_, _, _) =>
        blockOnce.getAndSet(false).map(b => if (b) Some(JsonObject("blocked" -> true.asJson)) else None)
      after: Callbacks.AfterTool = (_, _, _, r) => IO.pure(Some(r.add("checked", true.asJson)))
      h <- Harness(
        LlmAgent(
          "a",
          model = Some(llm),
          tools = List(tool),
          beforeToolCallbacks = List(before),
          afterToolCallbacks = List(after)
        )
      )
      e1 <- h.send("1")
      r1 <- ran.get
      e2 <- h.send("2")
      r2 <- ran.get
    } yield {
      assertEquals(r1, false)
      assertEquals(e1(1).functionResponses.head.response("blocked"), Some(Json.True))
      assertEquals(r2, true)
      assertEquals(e2(1).functionResponses.head.response.toMap, Map("v" -> 1.asJson, "checked" -> Json.True))
    }
  }

  test("plugins run before agent callbacks, can end a run early, and can rewrite what the caller sees") {
    final class Guard(log: Ref[IO, List[String]]) extends BasePlugin {
      val name                                                            = "guard"
      override def beforeRun(ctx: InvocationContext): IO[Option[Content]] =
        IO.pure(ctx.userContent.filter(_.text.contains("forbidden")).map(_ => Content.model("Blocked by policy.")))
      override def beforeModel(ctx: CallbackContext, request: LlmRequest): IO[ModelCall] =
        log.update(_ :+ "plugin").as(ModelCall.Proceed(request))
      override def onEvent(ctx: InvocationContext, event: Event): IO[Option[Event]] =
        IO.pure(Some(event.copy(customMetadata = JsonObject("seen" -> true.asJson))))
      override def beforeTool(tool: BaseTool, args: JsonObject, ctx: ToolContext): IO[Option[JsonObject]] =
        IO.pure(None)
    }
    for {
      log <- Ref.of[IO, List[String]](Nil)
      llm <- ScriptedLlm.of(Replies.text("hello"))
      agent = LlmAgent(
        "a",
        model = Some(llm),
        beforeModelCallbacks = List((_, r) => log.update(_ :+ "agent").as(ModelCall.Proceed(r)))
      )
      h       <- Harness(agent, plugins = List(new Guard(log)))
      blocked <- h.send("something forbidden")
      normal  <- h.send("hi")
      order   <- log.get
      s       <- h.session
    } yield {
      assertEquals(blocked.map(_.text), List("Blocked by policy."))
      assertEquals(blocked.head.author, "model")
      assertEquals(normal.map(_.text), List("hello"))
      assertEquals(normal.head.customMetadata("seen"), Some(Json.True))
      assert(s.events.forall(_.customMetadata.isEmpty), "onEvent changes what the caller sees, not what is stored")
      assertEquals(order, List("plugin", "agent"))
    }
  }
}
