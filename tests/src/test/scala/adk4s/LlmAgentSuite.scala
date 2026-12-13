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

import adk4s.Fixtures._
import adk4s.agents._
import adk4s.models.LlmResponse
import adk4s.testkit.{Replies, ScriptedLlm}
import adk4s.tools.{FunctionTool, ToolContext}
import adk4s.types._
import cats.effect.{IO, Ref}
import io.circe.syntax._
import io.circe.{Json, JsonObject}
import munit.CatsEffectSuite

class LlmAgentSuite extends CatsEffectSuite {

  test("a plain answer is one final event, persisted after the user's message") {
    for {
      llm    <- ScriptedLlm.of(Replies.text("Hello!"))
      h      <- Harness(LlmAgent("greeter", model = Some(llm), instruction = "Be nice."))
      events <- h.send("Hi")
      s      <- h.session
      sent   <- llm.requests
    } yield {
      assertEquals(events.map(_.text), List("Hello!"))
      assertEquals(events.head.author, "greeter")
      assert(events.head.isFinalResponse)
      assertEquals(s.events.map(_.author), Vector("user", "greeter"))
      val system = sent.head.config.systemInstruction.getOrElse("")
      assert(system.startsWith("Be nice."), system)
      assert(system.contains("""Your internal name is "greeter"."""), system)
      assertEquals(sent.head.contents, List(Content.user("Hi")))
      assertEquals(sent.head.model, Some("scripted-model"))
    }
  }

  test("a tool call runs the tool, sends its response back, and ends on the model's answer") {
    for {
      cities <- Ref.of[IO, List[String]](Nil)
      llm    <- ScriptedLlm.of(
        Replies.call("get_weather", JsonObject("city" -> "Paris".asJson)),
        Replies.text("It is sunny.")
      )
      h      <- Harness(LlmAgent("weather", model = Some(llm), tools = List(weatherTool(cities))))
      events <- h.send("Weather in Paris?")
      sent   <- llm.requests
      asked  <- cities.get
    } yield {
      assertEquals(asked, List("Paris"))
      assertEquals(events.size, 3)
      val call     = events.head.functionCalls.head
      val response = events(1).functionResponses.head
      assert(call.id.exists(_.startsWith("adk-")), s"client id expected, got ${call.id}")
      assertEquals(response.id, call.id)
      assertEquals(response.response("forecast"), Some(Json.fromString("Sunny in Paris")))
      assertEquals(events(1).content.flatMap(_.role), Some(Role.User))
      assertEquals(events.last.text, "It is sunny.")
      // The first request declares the tool; the second carries the call and its response.
      assertEquals(sent.head.config.functionDeclarations.map(_.name), List("get_weather"))
      assertEquals(sent(1).contents.map(_.role), List(Some("user"), Some("model"), Some("user")))
      assertEquals(sent(1).contents(2).functionResponses.map(_.name), List("get_weather"))
    }
  }

  test("parallel calls in one reply are answered together, in call order") {
    for {
      cities <- Ref.of[IO, List[String]](Nil)
      llm    <- ScriptedLlm.of(
        Replies.calls(
          ("get_weather", JsonObject("city" -> "Paris".asJson), Some("c1")),
          ("get_weather", JsonObject("city" -> "Rome".asJson), Some("c2"))
        ),
        Replies.text("Both sunny.")
      )
      h      <- Harness(LlmAgent("weather", model = Some(llm), tools = List(weatherTool(cities))))
      events <- h.send("Paris and Rome?")
    } yield {
      assertEquals(events(1).functionResponses.flatMap(_.id), List("c1", "c2"))
      assertEquals(events.last.text, "Both sunny.")
    }
  }

  test("invalid arguments and unknown tools come back to the model as errors") {
    for {
      cities <- Ref.of[IO, List[String]](Nil)
      llm    <- ScriptedLlm.of(
        Replies.calls(
          ("get_weather", JsonObject("town" -> "Paris".asJson), Some("c1")),
          ("nope", JsonObject.empty, Some("c2"))
        ),
        Replies.text("Sorry.")
      )
      h      <- Harness(LlmAgent("weather", model = Some(llm), tools = List(weatherTool(cities))))
      events <- h.send("?")
      asked  <- cities.get
    } yield {
      val responses = events(1).functionResponses
      assert(responses.head.response("error").exists(_.asString.exists(_.contains("arguments are invalid"))))
      assert(responses(1).response("error").exists(_.asString.exists(_.contains("Tool 'nope' not found"))))
      assertEquals(asked, Nil)
    }
  }

  test("outputKey saves the final answer to state; {key} reads state into instructions") {
    for {
      llm <- ScriptedLlm.of(Replies.text("Paris"))
      agent = LlmAgent(
        "capital",
        model = Some(llm),
        instruction = "Country: {country}. Mood: {mood?}.",
        outputKey = Some("answer")
      )
      h    <- Harness(agent, state = Map("country" -> "France".asJson))
      _    <- h.send("Capital?")
      s    <- h.session
      sent <- llm.requests
    } yield {
      assertEquals(s.state.get("answer"), Some(Json.fromString("Paris")))
      assertEquals(sent.head.config.systemInstruction.map(_.take(24)), Some("Country: France. Mood: ."))
    }
  }

  test("a missing state variable in an instruction fails the run") {
    for {
      llm    <- ScriptedLlm.of(Replies.text("x"))
      h      <- Harness(LlmAgent("a", model = Some(llm), instruction = "Hello {name}"))
      result <- h.send("hi").attempt
    } yield assert(result.left.exists(_.getMessage.contains("Context variable not found: `name`")))
  }

  test("outputSchema asks for JSON and stores the parsed value") {
    val schema = Schema.obj("city" -> Schema.string)("city")
    for {
      llm  <- ScriptedLlm.of(Replies.text("""{"city":"Paris"}"""))
      h    <- Harness(LlmAgent("s", model = Some(llm), outputSchema = Some(schema), outputKey = Some("out")))
      _    <- h.send("?")
      s    <- h.session
      sent <- llm.requests
    } yield {
      assertEquals(sent.head.config.responseSchema, Some(schema))
      assertEquals(s.state.get("out"), Some(Json.obj("city" -> "Paris".asJson)))
    }
  }

  test("tools write state through the tool context, and the write is persisted with the response") {
    val counter = FunctionTool.raw("bump", "Increments the counter.") { (_, ctx: ToolContext) =>
      for {
        n <- ctx.state.getAs[Int]("count")
        _ <- ctx.state.set("count", n.getOrElse(0) + 1)
        _ <- ctx.state.set("temp:scratch", "x")
      } yield JsonObject("ok" -> true.asJson)
    }
    for {
      llm    <- ScriptedLlm.of(Replies.call("bump"), Replies.text("done"))
      h      <- Harness(LlmAgent("c", model = Some(llm), tools = List(counter)), state = Map("count" -> 41.asJson))
      events <- h.send("bump")
      s      <- h.session
    } yield {
      assertEquals(events(1).actions.stateDelta.get("count"), Some(42.asJson))
      assertEquals(s.state.get("count"), Some(42.asJson))
      assert(!s.state.contains("temp:scratch"), "temp: state must not be persisted")
      assert(s.events.forall(!_.actions.stateDelta.contains("temp:scratch")))
    }
  }

  test("a long-running tool pauses the turn; its later response resumes the same agent") {
    val approve =
      FunctionTool.raw("ask_approval", "Asks a human to approve.")((_, _) => IO.pure(JsonObject.empty)).asLongRunning
    for {
      llm   <- ScriptedLlm.of(Replies.call("ask_approval", id = Some("call-1")), Replies.text("Approved, booking it."))
      h     <- Harness(LlmAgent("booker", model = Some(llm), tools = List(approve)))
      first <- h.send("Book it")
      response = Content(
        Some(Role.User),
        List(Part.functionResponse("ask_approval", JsonObject("approved" -> true.asJson), Some("call-1")))
      )
      second <- h.sendContent(response)
      sent   <- llm.requests
    } yield {
      assertEquals(first.size, 1, "no function response event while the tool is pending")
      assert(first.head.longRunningToolIds.contains("call-1"))
      assert(first.head.isFinalResponse)
      assertEquals(second.map(_.text), List("Approved, booking it."))
      assertEquals(sent(1).contents.last.functionResponses.flatMap(_.id), List("call-1"))
      assert(sent.head.config.functionDeclarations.head.description.contains("long-running operation"))
    }
  }

  test("SSE streaming emits partial chunks that share an id and are not persisted") {
    for {
      llm    <- ScriptedLlm.streamed(Replies.chunks("Hel", "lo"))
      h      <- Harness(LlmAgent("s", model = Some(llm)))
      events <- h.send("hi", RunConfig(streamingMode = StreamingMode.Sse))
      s      <- h.session
    } yield {
      assertEquals(events.map(_.isPartial), List(true, true, false))
      assertEquals(events.map(_.id).distinct.size, 1)
      assertEquals(s.events.map(_.text), Vector("hi", "Hello"))
    }
  }

  test("the LLM call limit fails a run that loops") {
    val noop = FunctionTool.raw("noop", "Does nothing.")((_, _) => IO.pure(JsonObject("ok" -> true.asJson)))
    for {
      llm    <- ScriptedLlm.of(List.fill(5)(Replies.call("noop")): _*)
      h      <- Harness(LlmAgent("loop", model = Some(llm), tools = List(noop)))
      result <- h.send("go", RunConfig(maxLlmCalls = 3)).attempt
    } yield assert(result.left.exists(_.isInstanceOf[LlmCallsLimitExceeded]), result.toString)
  }

  test("a model error is raised, unless an on-model-error callback answers instead") {
    val boom = new RuntimeException("overloaded")
    for {
      failing  <- ScriptedLlm.scripted(Left(boom))
      h1       <- Harness(LlmAgent("a", model = Some(failing)))
      r1       <- h1.send("hi").attempt
      failing2 <- ScriptedLlm.scripted(Left(boom))
      agent = LlmAgent(
        "a",
        model = Some(failing2),
        onModelErrorCallbacks = List((_, _, e) => IO.pure(Some(LlmResponse.text(s"fallback: ${e.getMessage}"))))
      )
      h2 <- Harness(agent)
      r2 <- h2.send("hi")
    } yield {
      assertEquals(r1.left.map(_.getMessage), Left("overloaded"))
      assertEquals(r2.map(_.text), List("fallback: overloaded"))
    }
  }

  test("a sub-agent without a model uses its ancestor's") {
    for {
      llm <- ScriptedLlm.of(Replies.transfer("child"), Replies.text("from child"))
      child = LlmAgent("child", description = "answers")
      root  = LlmAgent("root", model = Some(llm), subAgents = List(child))
      h      <- Harness(root)
      events <- h.send("hi")
    } yield assertEquals(events.last.author, "child")
  }
}
