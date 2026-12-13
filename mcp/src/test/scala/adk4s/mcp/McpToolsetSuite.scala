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

package adk4s.mcp

import adk4s.agents.LlmAgent
import adk4s.runner.InMemoryRunner
import adk4s.testkit.{Replies, ScriptedLlm}
import adk4s.types.Content
import cats.effect.{IO, Ref}
import io.circe.syntax._
import io.circe.{Decoder, Json, JsonObject}
import munit.CatsEffectSuite
import whiskers._
import whiskers.client.{ClientTransport, McpClient}
import whiskers.server._

final case class Convert(amount: Double, to: String)
object Convert {
  implicit val decoder: Decoder[Convert] = Decoder.forProduct2("amount", "to")(Convert.apply)
}

/** A small currency server, in memory: the toolset talks to it through whiskers' real JSON codecs. */
object CurrencyServer {
  private val rates = Map("EUR" -> 1.0, "USD" -> 1.5, "GBP" -> 0.75)

  private val convertTool = Tool(
    "convert",
    "Converts an amount of euros to another currency. Use it for any currency question.",
    JsonObject(
      "type"       -> "object".asJson,
      "properties" -> Json.obj(
        "amount" -> Json.obj("type" -> "number".asJson),
        "to"     -> Json.obj("type" -> "string".asJson, "enum" -> rates.keys.toList.sorted.asJson)
      ),
      "required" -> List("amount", "to").asJson
    )
  ).withAnnotations(ToolAnnotations(readOnlyHint = Some(true)))

  private val ratesTool =
    Tool("list_rates", "Lists the exchange rates from euros. Use it to see which currencies exist.", Tool.NoArguments)
      .withAnnotations(ToolAnnotations(readOnlyHint = Some(true)))

  private val resetTool = Tool("reset_rates", "Resets the rates. Use it only when asked to.", Tool.NoArguments)
    .withAnnotations(ToolAnnotations(destructiveHint = Some(true)))

  def apply(calls: Ref[IO, List[String]]): McpServer[IO] =
    McpServer
      .builder[IO](Implementation("currency", "1.0.0"))
      .withTool(ServerTool.simple[IO, Convert](convertTool) { c =>
        calls.update(_ :+ s"convert ${c.to}") *>
          IO.pure(rates.get(c.to) match {
            case Some(rate) =>
              CallToolResult.structured(Json.obj("amount" -> (c.amount * rate).asJson, "currency" -> c.to.asJson))
            case None => CallToolResult.error(s"Unknown currency ${c.to}.")
          })
      })
      .withTool(
        ServerTool.simple[IO, JsonObject](ratesTool)(_ => IO.pure(CallToolResult.text("EUR 1.0, USD 1.5, GBP 0.75")))
      )
      .withTool(
        ServerTool.simple[IO, JsonObject](resetTool)(_ => calls.update(_ :+ "reset").as(CallToolResult.text("Reset.")))
      )
      .build
}

class McpToolsetSuite extends CatsEffectSuite {

  private def toolset(calls: Ref[IO, List[String]]): IO[McpToolset] =
    McpClient(ClientTransport.local(CurrencyServer(calls)), Implementation("test", "0")).map(McpToolset(_))

  private def run(agent: LlmAgent, message: String) =
    InMemoryRunner(agent).flatMap { runner =>
      runner.sessionService.createSession(runner.appName, "u").flatMap { s =>
        runner.runAsync("u", s.id, Content.user(message)).compile.toList
      }
    }

  test("the model sees the server's tools, and a call goes to the server and comes back as text_output") {
    for {
      calls <- Ref.of[IO, List[String]](Nil)
      set   <- toolset(calls)
      llm   <- ScriptedLlm.of(
        Replies.call("convert", JsonObject("amount" -> 10.asJson, "to" -> "USD".asJson)),
        Replies.text("10 € is 15 $.")
      )
      events <- run(LlmAgent("cashier", model = Some(llm), toolsets = List(set)), "10 euros in dollars?")
      sent   <- llm.requests
      seen   <- calls.get
    } yield {
      val declared = sent.head.config.functionDeclarations
      assertEquals(declared.map(_.name).sorted, List("convert", "list_rates", "reset_rates"))
      val convert = declared.find(_.name == "convert").get
      assert(convert.description.startsWith("Converts an amount"))
      assertEquals(
        convert.parameters.flatMap(_.hcursor.downField("required").as[List[String]].toOption),
        Some(List("amount", "to"))
      )

      assertEquals(seen, List("convert USD"))
      val response = events.flatMap(_.functionResponses).head.response
      assertEquals(
        response("text_output"),
        Some(Json.arr(Json.obj("amount" -> 15.0.asJson, "currency" -> "USD".asJson)))
      )
      assertEquals(events.last.text, "10 € is 15 $.")
    }
  }

  test("a tool failure reported by the server reaches the model as an error, as upstream") {
    for {
      calls <- Ref.of[IO, List[String]](Nil)
      set   <- toolset(calls)
      llm   <- ScriptedLlm.of(
        Replies.call("convert", JsonObject("amount" -> 1.asJson, "to" -> "JPY".asJson)),
        Replies.text("Sorry.")
      )
      events <- run(LlmAgent("cashier", model = Some(llm), toolsets = List(set)), "1 euro in yen?")
    } yield {
      val response = events.flatMap(_.functionResponses).head.response
      assertEquals(response("error"), Some("Tool execution failed. Details: Unknown currency JPY.".asJson))
    }
  }

  test("filters, predicates on annotations and prefixes shape what the model sees") {
    for {
      calls <- Ref.of[IO, List[String]](Nil)
      set   <- toolset(calls)
      readOnly = set
        .withToolPredicate((t, _) => t.annotations.exists(_.readOnlyHint.contains(true)))
        .withToolNamePrefix("fx")
      named = set.withToolFilter("list_rates")
      llm    <- ScriptedLlm.of(Replies.call("fx_list_rates"), Replies.text("Here."))
      events <- run(LlmAgent("cashier", model = Some(llm), toolsets = List(readOnly)), "rates?")
      sent   <- llm.requests
      llm2   <- ScriptedLlm.of(Replies.text("ok"))
      _      <- run(LlmAgent("other", model = Some(llm2), toolsets = List(named)), "hi")
      sent2  <- llm2.requests
    } yield {
      assertEquals(sent.head.config.functionDeclarations.map(_.name).sorted, List("fx_convert", "fx_list_rates"))
      // The prefixed name reaches the model; the server still gets its own name.
      assertEquals(events.flatMap(_.functionResponses).head.name, "fx_list_rates")
      assertEquals(
        events.flatMap(_.functionResponses).head.response("text_output"),
        Some(Json.arr(Json.obj("text" -> "EUR 1.0, USD 1.5, GBP 0.75".asJson)))
      )
      assertEquals(sent2.head.config.functionDeclarations.map(_.name), List("list_rates"))
    }
  }

  test("the structured and fullResult mappers keep MCP's typed results") {
    for {
      calls  <- Ref.of[IO, List[String]](Nil)
      client <- McpClient(ClientTransport.local(CurrencyServer(calls)), Implementation("test", "0"))
      tool = Tool("convert", "", Tool.NoArguments)
      result <- client.callTool("convert", JsonObject("amount" -> 2.asJson, "to" -> "GBP".asJson))
    } yield {
      assertEquals(
        CallToolResultMapper.structured(tool, result),
        JsonObject("amount" -> 1.5.asJson, "currency" -> "GBP".asJson)
      )
      val full = CallToolResultMapper.fullResult(tool, result)
      assert(full.contains("content") && full.contains("structuredContent"), full.toString)
    }
  }
}
