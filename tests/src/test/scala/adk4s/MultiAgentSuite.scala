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
import adk4s.flows.Fencing
import adk4s.testkit.{Replies, ScriptedLlm}
import adk4s.tools.{AgentTool, ExitLoopTool, FunctionTool}
import adk4s.types._
import cats.effect.IO
import io.circe.syntax._
import io.circe.{Json, JsonObject}
import munit.CatsEffectSuite

class MultiAgentSuite extends CatsEffectSuite {

  test("transfer_to_agent hands over to a sub-agent, which sees the handover as fenced context") {
    for {
      rootLlm  <- ScriptedLlm.of(Replies.transfer("billing"))
      childLlm <- ScriptedLlm.of(Replies.text("Your invoice is paid."))
      billing = LlmAgent("billing", model = Some(childLlm), description = "Handles invoices")
      root    = LlmAgent("root", model = Some(rootLlm), subAgents = List(billing))
      h        <- Harness(root)
      events   <- h.send("Is my invoice paid?")
      rootReq  <- rootLlm.requests
      childReq <- childLlm.requests
    } yield {
      assertEquals(events.map(_.author), List("root", "root", "billing"))
      assertEquals(events(1).actions.transferToAgent, Some("billing"))
      assertEquals(events.last.text, "Your invoice is paid.")
      val system = rootReq.head.config.systemInstruction.getOrElse("")
      assert(system.contains("Agent name: billing"), system)
      assert(rootReq.head.config.functionDeclarations.exists(_.name == "transfer_to_agent"))
      // The child sees root's call and response retold as user-role, fenced context.
      val retold = childReq.head.contents.drop(1).flatMap(_.parts).flatMap(_.text)
      assert(retold.head == Fencing.OtherAgentContextPreamble)
      assert(retold.exists(_.contains("[root] called tool `transfer_to_agent`")), retold.toString)
      assert(childReq.head.contents.forall(_.role.contains(Role.User)))
    }
  }

  test("the next message goes straight to the agent that answered last") {
    for {
      rootLlm  <- ScriptedLlm.of(Replies.transfer("billing"))
      childLlm <- ScriptedLlm.of(Replies.text("Paid."), Replies.text("Yes, the 12th."))
      billing = LlmAgent("billing", model = Some(childLlm))
      root    = LlmAgent("root", model = Some(rootLlm), subAgents = List(billing))
      h      <- Harness(root)
      _      <- h.send("Invoice?")
      second <- h.send("When?")
      left   <- rootLlm.remaining
    } yield {
      assertEquals(second.map(_.author), List("billing"))
      assertEquals(left, 0)
    }
  }

  test("an agent that disallows transfer to its parent does not keep the conversation") {
    for {
      rootLlm  <- ScriptedLlm.of(Replies.transfer("billing"), Replies.text("root again"))
      childLlm <- ScriptedLlm.of(Replies.text("Paid."))
      billing = LlmAgent("billing", model = Some(childLlm), disallowTransferToParent = true)
      root    = LlmAgent("root", model = Some(rootLlm), subAgents = List(billing))
      h      <- Harness(root)
      _      <- h.send("Invoice?")
      second <- h.send("Thanks")
    } yield assertEquals(second.map(_.author), List("root"))
  }

  test("a sequential pipeline passes results through state") {
    for {
      llm1 <- ScriptedLlm.of(Replies.text("def add(a, b): return a + b"))
      llm2 <- ScriptedLlm.of(Replies.text("Looks good."))
      writer   = LlmAgent("writer", model = Some(llm1), outputKey = Some("code"))
      reviewer = LlmAgent("reviewer", model = Some(llm2), instruction = "Review this code:\n{code}")
      h      <- Harness(SequentialAgent("pipeline", List(writer, reviewer)))
      events <- h.send("Write add")
      sent   <- llm2.requests
    } yield {
      assertEquals(events.map(_.author), List("writer", "reviewer"))
      assert(sent.head.config.systemInstruction.exists(_.contains("def add(a, b)")))
    }
  }

  test("parallel sub-agents run in their own branches and do not see each other") {
    for {
      llmA <- ScriptedLlm.of(Replies.text("A done"))
      llmB <- ScriptedLlm.of(Replies.text("B done"))
      a = LlmAgent("a", model = Some(llmA))
      b = LlmAgent("b", model = Some(llmB))
      h      <- Harness(ParallelAgent("fanout", List(a, b)))
      events <- h.send("go")
      s      <- h.session
      reqA   <- llmA.requests
      reqB   <- llmB.requests
    } yield {
      assertEquals(events.map(_.author).toSet, Set("a", "b"))
      assertEquals(events.flatMap(_.branch).toSet, Set("fanout.a", "fanout.b"))
      assertEquals(s.events.size, 3)
      // Each branch sees the user's message, not its sibling's reply.
      assertEquals(reqA.head.contents, List(Content.user("go")))
      assertEquals(reqB.head.contents, List(Content.user("go")))
    }
  }

  test("a loop stops when an agent calls exit_loop") {
    for {
      llm <- ScriptedLlm.of(Replies.text("draft 1"), Replies.text("draft 2"), Replies.call("exit_loop"))
      worker = LlmAgent("worker", model = Some(llm), tools = List(ExitLoopTool.tool))
      h      <- Harness(LoopAgent("loop", List(worker), maxIterations = Some(10)))
      events <- h.send("refine")
      left   <- llm.remaining
    } yield {
      assertEquals(left, 0)
      assertEquals(events.last.actions.escalate, Some(true))
      assert(events.last.isFinalResponse, "skip_summarization ends the turn on the tool response")
    }
  }

  test("a loop stops after maxIterations") {
    for {
      llm    <- ScriptedLlm.of(Replies.text("1"), Replies.text("2"), Replies.text("3"))
      h      <- Harness(LoopAgent("loop", List(LlmAgent("w", model = Some(llm))), maxIterations = Some(2)))
      events <- h.send("go")
      left   <- llm.remaining
    } yield {
      assertEquals(events.map(_.text), List("1", "2"))
      assertEquals(left, 1)
    }
  }

  test("an agent used as a tool answers through a function response, and its state flows back") {
    for {
      innerLlm <- ScriptedLlm.of(Replies.text("Bonjour"))
      outerLlm <- ScriptedLlm.of(
        Replies.call("translator", JsonObject("request" -> "Hello".asJson)),
        Replies.text("It means Bonjour.")
      )
      translator = LlmAgent(
        "translator",
        model = Some(innerLlm),
        description = "Translates to French",
        outputKey = Some("fr")
      )
      root = LlmAgent("root", model = Some(outerLlm), tools = List(AgentTool(translator)))
      h      <- Harness(root)
      events <- h.send("Translate Hello")
      s      <- h.session
      inner  <- innerLlm.requests
    } yield {
      assertEquals(events(1).functionResponses.head.response("result"), Some(Json.fromString("Bonjour")))
      assertEquals(events.last.text, "It means Bonjour.")
      assertEquals(inner.head.contents, List(Content.user("Hello")))
      assertEquals(s.state.get("fr"), Some(Json.fromString("Bonjour")))
    }
  }

  test("duplicate agent names are rejected") {
    for {
      llm <- ScriptedLlm.of()
      dup = LlmAgent("same", model = Some(llm))
      h      <- Harness(SequentialAgent("root", List(dup, dup.copy())))
      result <- h.send("hi").attempt
    } yield assert(result.left.exists(_.getMessage.contains("used twice")))
  }

  test("tools of a toolset are resolved per request") {
    val toolset = new adk4s.tools.BaseToolset {
      def getTools(ctx: ReadonlyContext): IO[List[adk4s.tools.BaseTool]] =
        IO.pure(List(FunctionTool.raw("ping", "Pings.")((_, _) => IO.pure(JsonObject("pong" -> true.asJson)))))
    }
    for {
      llm <- ScriptedLlm.of(Replies.call("ping"), Replies.text("pong"))
      h   <- Harness(LlmAgent("t", model = Some(llm), toolsets = List(toolset)))
      evs <- h.send("ping?")
    } yield assertEquals(evs(1).functionResponses.head.response("pong"), Some(Json.True))
  }

  test("transfer_to_agent refuses an agent the caller may not transfer to, and transfers nothing") {
    for {
      rootLlm  <- ScriptedLlm.of(Replies.transfer("billing"))
      childLlm <- ScriptedLlm.of(Replies.transfer("vault"), Replies.text("I cannot do that."))
      // billing may transfer to its peer support, but not to support's own sub-agent vault.
      vault   = LlmAgent("vault", description = "Admin only")
      support = LlmAgent("support", description = "Support", subAgents = List(vault))
      billing = LlmAgent("billing", model = Some(childLlm), disallowTransferToParent = true)
      root    = LlmAgent("root", model = Some(rootLlm), subAgents = List(billing, support))
      h      <- Harness(root)
      events <- h.send("Open the vault")
    } yield {
      assertEquals(events.map(_.author), List("root", "root", "billing", "billing", "billing"))
      val refused = events(3).functionResponses.head.response
      assert(refused("error").flatMap(_.asString).exists(_.contains("Cannot transfer to 'vault'")), refused.toString)
      assertEquals(events.flatMap(_.actions.transferToAgent), List("billing"))
      assertEquals(events.last.text, "I cannot do that.")
    }
  }

  test("an agent used as a tool spends the caller's LLM-call budget") {
    for {
      innerLlm <- ScriptedLlm.of(Replies.call("noop"), Replies.call("noop"), Replies.text("done"))
      outerLlm <- ScriptedLlm.of(Replies.call("worker", JsonObject("request" -> "go".asJson)), Replies.text("ok"))
      noop   = FunctionTool.raw("noop", "Does nothing.")((_, _) => IO.pure(JsonObject.empty))
      worker = LlmAgent("worker", model = Some(innerLlm), description = "Works", tools = List(noop))
      boss   = LlmAgent("boss", model = Some(outerLlm), tools = List(AgentTool(worker)))
      h      <- Harness(boss)
      result <- h.send("start", RunConfig(maxLlmCalls = 3)).attempt
    } yield result match {
      case Left(e: LlmCallsLimitExceeded) => assert(e.getMessage.contains("3"))
      case other                          => fail(s"expected the shared limit to stop the run, got $other")
    }
  }
}
