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

package adk4s.openai

import adk4s.agents.{LlmAgent, RunConfig, StreamingMode}
import adk4s.events.Event
import adk4s.runner.InMemoryRunner
import adk4s.tools.FunctionTool
import adk4s.types.{Content, Schema}
import cats.effect.{IO, Ref}
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax._
import munit.CatsEffectSuite
import org.http4s._
import org.http4s.client.Client
import org.http4s.dsl.io._
import org.http4s.headers.Authorization
import org.http4s.implicits._

/** A fake Chat Completions server: answers each POST with the next scripted body, and records requests. */
final case class FakeServer(client: Client[IO], seen: Ref[IO, Vector[(Request[IO], Json)]]) {
  def bodies: IO[Vector[Json]] = seen.get.map(_.map(_._2))
}

class OpenAiLlmSuite extends CatsEffectSuite {

  private def fakeServer(replies: (Status, String, MediaType)*): IO[FakeServer] =
    for {
      script <- Ref.of[IO, List[(Status, String, MediaType)]](replies.toList)
      seen   <- Ref.of[IO, Vector[(Request[IO], Json)]](Vector.empty)
      app = HttpRoutes
        .of[IO] { case req @ POST -> Root / "v1" / "chat" / "completions" =>
          for {
            text <- req.bodyText.compile.string
            json <- IO.fromEither(parse(text))
            _    <- seen.update(_ :+ ((req, json)))
            next <- script.modify {
              case h :: t => (t, h)
              case Nil    =>
                (
                  Nil,
                  (Status.InternalServerError, """{"error":{"message":"no reply left"}}""", MediaType.application.json)
                )
            }
            (status, body, media) = next
          } yield Response[IO](status).withEntity(body).withContentType(headers.`Content-Type`(media))
        }
        .orNotFound
    } yield FakeServer(Client.fromHttpApp(app), seen)

  private def json(body: String)   = (Status.Ok, body, MediaType.application.json)
  private def sse(chunks: String*) =
    (Status.Ok, chunks.map(c => s"data: $c\n\n").mkString + "data: [DONE]\n\n", MediaType.`text/event-stream`)

  private def completion(message: Json, finish: String) =
    Json
      .obj(
        "id"      -> "chatcmpl-1".asJson,
        "model"   -> "test-model".asJson,
        "choices" -> Json.arr(Json.obj("index" -> 0.asJson, "message" -> message, "finish_reason" -> finish.asJson)),
        "usage" -> Json.obj("prompt_tokens" -> 10.asJson, "completion_tokens" -> 5.asJson, "total_tokens" -> 15.asJson)
      )
      .noSpaces

  private val weather = FunctionTool.raw(
    "get_weather",
    "Returns the weather in a city.",
    Schema.obj("city" -> Schema.string("The city"))("city")
  )((args, _) =>
    IO.pure(io.circe.JsonObject("forecast" -> s"Sunny in ${args("city").flatMap(_.asString).getOrElse("?")}".asJson))
  )

  private def run(
      llm: OpenAiLlm,
      text: String,
      config: RunConfig = RunConfig.default,
      outputSchema: Option[Json] = None
  ): IO[List[Event]] =
    for {
      runner <- InMemoryRunner(
        LlmAgent(
          "weather",
          model = Some(llm),
          instruction = "Be brief.",
          tools = List(weather),
          outputSchema = outputSchema
        )
      )
      session <- runner.sessionService.createSession(runner.appName, "u")
      events  <- runner.runAsync("u", session.id, Content.user(text), config).compile.toList
    } yield events

  private val config = OpenAiConfig.compatible("http://fake/v1", Some("sk-test"))

  test("a tool loop: tool_calls become function calls, responses go back as tool messages") {
    val call = Json.obj(
      "role"       -> "assistant".asJson,
      "content"    -> Json.Null,
      "tool_calls" -> Json.arr(
        Json.obj(
          "id"       -> "call_1".asJson,
          "type"     -> "function".asJson,
          "function" -> Json.obj("name" -> "get_weather".asJson, "arguments" -> """{"city":"Paris"}""".asJson)
        )
      )
    )
    for {
      server <- fakeServer(
        json(completion(call, "tool_calls")),
        json(completion(Json.obj("role" -> "assistant".asJson, "content" -> "Sunny in Paris.".asJson), "stop"))
      )
      events <- run(OpenAiLlm(server.client, config, "test-model"), "Paris?")
      bodies <- server.bodies
      reqs   <- server.seen.get
    } yield {
      assertEquals(events.head.functionCalls.map(_.id), List(Some("call_1")))
      assertEquals(events.last.text, "Sunny in Paris.")
      assertEquals(events.last.usageMetadata.flatMap(_.totalTokenCount), Some(15))
      assertEquals(reqs.head._1.headers.get[Authorization].map(_.credentials.toString), Some("Bearer sk-test"))
      val first = bodies.head.hcursor
      assertEquals(first.get[String]("model"), Right("test-model"))
      assertEquals(first.downField("tools").downN(0).downField("function").get[String]("name"), Right("get_weather"))
      val messages = bodies(1).hcursor.downField("messages").values.get.toList
      assertEquals(
        messages.map(_.hcursor.get[String]("role").getOrElse("")),
        List("system", "user", "assistant", "tool")
      )
      assert(messages.head.hcursor.get[String]("content").exists(_.startsWith("Be brief.")))
      assertEquals(messages(2).hcursor.downField("tool_calls").downN(0).get[String]("id"), Right("call_1"))
      assertEquals(messages(3).hcursor.get[String]("tool_call_id"), Right("call_1"))
      assert(messages(3).hcursor.get[String]("content").exists(_.contains("Sunny in Paris")))
    }
  }

  test("streaming: text deltas are partial events; tool-call fragments are assembled by index") {
    def chunk(delta: Json, finish: Json = Json.Null) =
      Json
        .obj(
          "model"   -> "m".asJson,
          "choices" -> Json.arr(Json.obj("index" -> 0.asJson, "delta" -> delta, "finish_reason" -> finish))
        )
        .noSpaces
    def toolDelta(id: Option[String], name: Option[String], args: String) =
      Json.obj(
        "tool_calls" -> Json.arr(
          Json
            .obj(
              "index"    -> 0.asJson,
              "id"       -> id.asJson,
              "function" -> Json.obj("name" -> name.asJson, "arguments" -> args.asJson)
            )
            .dropNullValues
        )
      )
    for {
      server <- fakeServer(
        sse(
          chunk(Json.obj("role" -> "assistant".asJson, "content" -> "Let me check. ".asJson)),
          chunk(toolDelta(Some("call_9"), Some("get_weather"), "{\"ci")),
          chunk(toolDelta(None, None, "ty\":\"Rome\"}")),
          chunk(Json.obj(), "tool_calls".asJson)
        ),
        sse(
          chunk(Json.obj("content" -> "Sunny ".asJson)),
          chunk(Json.obj("content" -> "in Rome.".asJson)),
          chunk(Json.obj(), "stop".asJson)
        )
      )
      events <- run(OpenAiLlm(server.client, config, "m"), "Rome?", RunConfig(streamingMode = StreamingMode.Sse))
      bodies <- server.bodies
    } yield {
      val complete = events.filterNot(_.isPartial)
      assertEquals(
        complete.head.functionCalls.map(c => (c.id, c.name, c.args("city"))),
        List((Some("call_9"), "get_weather", Some("Rome".asJson)))
      )
      assertEquals(complete.head.text, "Let me check. ")
      assertEquals(complete.last.text, "Sunny in Rome.")
      assertEquals(events.filter(_.isPartial).map(_.text), List("Let me check. ", "Sunny ", "in Rome."))
      assertEquals(bodies.head.hcursor.get[Boolean]("stream"), Right(true))
      assertEquals(bodies.head.hcursor.downField("stream_options").get[Boolean]("include_usage"), Right(true))
    }
  }

  test("reasoning_content is a thought: shown, never sent back") {
    val msg =
      Json.obj("role" -> "assistant".asJson, "content" -> "42".asJson, "reasoning_content" -> "Thinking hard".asJson)
    for {
      server <- fakeServer(
        json(completion(msg, "stop")),
        json(completion(Json.obj("content" -> "again".asJson), "stop"))
      )
      llm = OpenAiLlm(server.client, config, "m")
      runner <- InMemoryRunner(LlmAgent("a", model = Some(llm)))
      s      <- runner.sessionService.createSession(runner.appName, "u")
      first  <- runner.runAsync("u", s.id, Content.user("q1")).compile.toList
      _      <- runner.runAsync("u", s.id, Content.user("q2")).compile.toList
      bodies <- server.bodies
    } yield {
      assertEquals(first.head.content.map(_.parts.map(_.isThought)), Some(List(true, false)))
      assertEquals(first.head.text, "42")
      assert(!bodies(1).noSpaces.contains("Thinking hard"))
    }
  }

  test("an output schema is sent as response_format, or described in the system message when turned off") {
    val schema = Schema.obj("answer" -> Schema.string)("answer")
    val reply  = json(completion(Json.obj("content" -> """{"answer":"yes"}""".asJson), "stop"))
    for {
      s1 <- fakeServer(reply)
      _  <- run(OpenAiLlm(s1.client, config, "m"), "?", outputSchema = Some(schema))
      b1 <- s1.bodies
      s2 <- fakeServer(reply)
      _  <- run(OpenAiLlm(s2.client, config.copy(jsonSchemaOutput = false), "m"), "?", outputSchema = Some(schema))
      b2 <- s2.bodies
    } yield {
      assertEquals(b1.head.hcursor.downField("response_format").get[String]("type"), Right("json_schema"))
      assertEquals(
        b1.head.hcursor.downField("response_format").downField("json_schema").downField("schema").focus,
        Some(schema)
      )
      assert(b2.head.hcursor.downField("response_format").focus.isEmpty)
      assert(b2.head.hcursor.downField("messages").downN(0).get[String]("content").exists(_.contains("JSON Schema")))
    }
  }

  test("presets name their parameters; config.extra goes through as is") {
    val openai = OpenAiLlm
      .toRequestBody(
        adk4s.models.LlmRequest(
          config = adk4s.types.GenerateContentConfig(
            systemInstruction = Some("sys"),
            maxOutputTokens = Some(100),
            extra = io.circe.JsonObject("reasoning_effort" -> "low".asJson)
          ),
          contents = List(Content.user("hi"))
        ),
        "gpt",
        OpenAiConfig.openai("k"),
        None,
        stream = false
      )
      .hcursor
    assertEquals(openai.get[Int]("max_completion_tokens"), Right(100))
    assertEquals(openai.get[String]("reasoning_effort"), Right("low"))
    assertEquals(openai.downField("messages").downN(0).get[String]("role"), Right("developer"))
    assertEquals(OpenAiConfig.ollama.baseUrl, uri"http://localhost:11434/v1")
  }

  test("an HTTP error fails the call with the server's message") {
    for {
      server <- fakeServer(
        (Status.BadRequest, """{"error":{"message":"model not found"}}""", MediaType.application.json)
      )
      result <- run(OpenAiLlm(server.client, config, "nope"), "hi").attempt
    } yield result match {
      case Left(OpenAiError(400, body)) => assert(body.contains("model not found"))
      case other                        => fail(s"expected OpenAiError(400), got $other")
    }
  }

  test("an event stream stops at [DONE] but is read to its end, so Ember can free the connection at once") {
    val sse = "data: {\"a\":1}\n\ndata: [DONE]\n\ndata: {\"after\":true}\n\n"
    for {
      finished <- Ref.of[IO, Boolean](false)
      body = fs2.Stream.emits(sse.getBytes("UTF-8")).covary[IO] ++ fs2.Stream.exec(finished.set(true))
      out  <- OpenAiLlm.sseData(body).compile.toList
      read <- finished.get
    } yield {
      assertEquals(out, List(Json.obj("a" -> 1.asJson)))
      assert(read, "the body was abandoned before its end")
    }
  }
}
