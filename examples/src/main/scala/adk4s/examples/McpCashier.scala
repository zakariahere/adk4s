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

package adk4s.examples

import adk4s.agents.{LlmAgent, RunConfig, StreamingMode}
import adk4s.mcp.McpToolset
import adk4s.openai.{OpenAiConfig, OpenAiLlm}
import adk4s.runner.InMemoryRunner
import adk4s.telemetry.Telemetry
import adk4s.types.Content
import cats.effect.{ExitCode, IO, IOApp, Resource}
import cats.syntax.all._
import com.comcast.ip4s._
import io.circe.syntax._
import io.circe.{Decoder, Json, JsonObject}
import org.http4s.implicits._
import org.typelevel.otel4s.oteljava.OtelJava
import whiskers._
import whiskers.http4s.WhiskersEmber
import whiskers.server._

import scala.jdk.CollectionConverters._

/**
 * An agent whose tools come from an MCP server, traced with OpenTelemetry.
 *
 * The example serves a small currency MCP server (whiskers) on http://127.0.0.1:8099/mcp, connects an `McpToolset` to
 * it over HTTP, and runs a scripted conversation on an OpenAI-compatible model. Spans go to the console by default; set
 * the usual `OTEL_*` variables to send them elsewhere (e.g.
 * `OTEL_TRACES_EXPORTER=otlp OTEL_EXPORTER_OTLP_ENDPOINT=http://localhost:4317`), and
 * `ADK_CAPTURE_MESSAGE_CONTENT_IN_SPANS=true` to record prompts and tool results.
 *
 * `sbt "examples/runMain adk4s.examples.McpCashier http://127.0.0.1:8080/v1 my-model @messages.txt"`
 */
object McpCashier extends IOApp {

  final case class Convert(amount: Double, from: String, to: String)
  implicit val convertDecoder: Decoder[Convert] = Decoder.forProduct3("amount", "from", "to")(Convert.apply)

  private val rates = Map("EUR" -> 1.0, "USD" -> 1.08, "GBP" -> 0.85, "JPY" -> 162.4, "CHF" -> 0.94)

  private val currencies = Json.obj("type" -> "string".asJson, "enum" -> rates.keys.toList.sorted.asJson)

  /** The MCP server: two read-only tools. */
  val currencyServer: McpServer[IO] =
    McpServer
      .builder[IO](Implementation("currency", "1.0.0"))
      .withInstructions("Exchange rates and conversions between a few currencies.")
      .withTool(
        ServerTool.simple[IO, Convert](
          Tool(
            "convert",
            "Converts an amount from one currency to another at today's rate. Use it for any conversion.",
            JsonObject(
              "type"       -> "object".asJson,
              "properties" -> Json
                .obj("amount" -> Json.obj("type" -> "number".asJson), "from" -> currencies, "to" -> currencies),
              "required" -> List("amount", "from", "to").asJson
            )
          ).withAnnotations(ToolAnnotations(readOnlyHint = Some(true)))
        ) { c =>
          IO.pure((rates.get(c.from), rates.get(c.to)).tupled match {
            case Some((from, to)) =>
              val value = BigDecimal(c.amount / from * to).setScale(2, BigDecimal.RoundingMode.HALF_UP)
              CallToolResult.structured(Json.obj("amount" -> value.asJson, "currency" -> c.to.asJson))
            case None =>
              CallToolResult.error(s"Unknown currency: use one of ${rates.keys.toList.sorted.mkString(", ")}.")
          })
        }
      )
      .withTool(
        ServerTool.simple[IO, JsonObject](
          Tool(
            "list_rates",
            "Lists today's rates against the euro. Use it to see which currencies exist.",
            Tool.NoArguments
          )
            .withAnnotations(ToolAnnotations(readOnlyHint = Some(true)))
        )(_ => IO.pure(CallToolResult.structured(rates.asJson)))
      )
      .build

  /** Console spans unless `OTEL_*` says otherwise. Environment variables and system properties take precedence. */
  private val otelDefaults = Map(
    "otel.service.name"     -> "adk4s-cashier",
    "otel.traces.exporter"  -> "logging",
    "otel.metrics.exporter" -> "none",
    "otel.logs.exporter"    -> "none"
  )

  def run(args: List[String]): IO[ExitCode] =
    args match {
      case baseUrl :: model :: rawMessages if rawMessages.nonEmpty =>
        val messages = rawMessages.flatMap { m =>
          if (m.startsWith("@")) scala.io.Source.fromFile(m.drop(1), "UTF-8").getLines().filter(_.trim.nonEmpty).toList
          else List(m)
        }
        val setup = for {
          otel      <- OtelJava.autoConfigured[IO](_.addPropertiesSupplier(() => otelDefaults.asJava))
          telemetry <- Resource.eval(Telemetry.create(otel.tracerProvider, otel.meterProvider))
          _         <- WhiskersEmber.server[IO](currencyServer, port = port"8099")
          fx        <- McpToolset.http(uri"http://127.0.0.1:8099/mcp")
          llm       <- OpenAiLlm.resource(OpenAiConfig.compatible(baseUrl), model)
        } yield (telemetry, fx, llm)

        setup.use { case (telemetry, fx, llm) =>
          val cashier = LlmAgent(
            "cashier",
            model = Some(llm),
            description = "Answers currency questions.",
            instruction = "Answer currency questions with your tools, in one short sentence.",
            toolsets = List(fx)
          )
          for {
            runner  <- InMemoryRunner(cashier, appName = "cashier", telemetry = telemetry)
            session <- runner.sessionService.createSession(runner.appName, "u")
            _       <- messages.traverse_ { message =>
              IO.println(s"\n>>> $message") *>
                runner
                  .runAsync("u", session.id, Content.user(message), RunConfig(streamingMode = StreamingMode.Sse))
                  .evalMap { e =>
                    if (e.isPartial) IO.unit
                    else {
                      val calls = e.functionCalls.map(c => s"CALL ${c.name}(${Json.fromJsonObject(c.args).noSpaces})")
                      val responses = e.functionResponses.map(r =>
                        s"RESPONSE ${r.name} -> ${Json.fromJsonObject(r.response).noSpaces}"
                      )
                      val text = e.content.map(_.text).filter(_.nonEmpty).toList
                      IO.println(s"[${e.author}] ${(calls ++ responses ++ text).mkString(" | ")}")
                    }
                  }
                  .compile
                  .drain
            }
          } yield ExitCode.Success
        }
      case _ => IO.println("usage: McpCashier <baseUrl> <model> <message>...").as(ExitCode(2))
    }
}
