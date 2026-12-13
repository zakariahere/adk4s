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
import adk4s.anthropic.AnthropicLlm
import adk4s.models.BaseLlm
import adk4s.openai.{OpenAiConfig, OpenAiLlm}
import adk4s.runner.InMemoryRunner
import adk4s.tools.{AgentTool, FunctionTool}
import adk4s.types.{Content, Schema}
import anthropic4s.{Anthropic4s, Model}
import cats.effect.{ExitCode, IO, IOApp, Resource}
import io.circe.{Decoder, Json}

/**
 * A small multi-agent desk on Claude: a coordinator that hands weather questions to a specialist (transfer) and asks a
 * copywriter for taglines (agent as a tool).
 *
 *   - `sbt examples/run`: on Claude; needs ANTHROPIC_API_KEY
 *   - `sbt "examples/run openai"`: on OpenAI or a compatible server; needs OPENAI_MODEL, and OPENAI_API_KEY and/or
 *     OPENAI_BASE_URL (e.g. http://localhost:11434/v1 for Ollama)
 *
 * Then chat; an empty line quits.
 */
object TravelDesk extends IOApp {

  final case class CityArgs(city: String)
  implicit val cityDecoder: Decoder[CityArgs] = Decoder.forProduct1("city")(CityArgs.apply)

  private val weatherTool = FunctionTool[CityArgs, Json](
    "get_weather",
    "Returns the current weather in a city.",
    Schema.obj("city" -> Schema.string("The city name, e.g. Lisbon"))("city")
  ) { args =>
    // A stand-in for a real weather API.
    val forecast = if (args.city.toLowerCase.contains("london")) "light rain, 14 °C" else "sunny, 24 °C"
    IO.pure(Json.obj("city" -> Json.fromString(args.city), "forecast" -> Json.fromString(forecast)))
  }

  private def model(provider: Option[String]): Resource[IO, BaseLlm] =
    provider match {
      case Some("openai") =>
        for {
          config <- Resource.eval(OpenAiConfig.fromEnv)
          name   <- Resource.eval(
            IO.fromOption(sys.env.get("OPENAI_MODEL").filter(_.nonEmpty))(
              new IllegalArgumentException("Set OPENAI_MODEL.")
            )
          )
          llm <- OpenAiLlm.resource(config, name)
        } yield llm
      case _ => Anthropic4s.fromEnv[IO].map(client => AnthropicLlm(client.messages, Model.ClaudeSonnet5_5))
    }

  def run(args: List[String]): IO[ExitCode] =
    model(args.headOption)
      .use { (llm: BaseLlm) =>
        IO.println(s"Model: ${llm.model}") *> desk(llm)
      }
      .as(ExitCode.Success)

  /** The agents of the desk, all on `llm`. */
  def deskAgent(llm: BaseLlm): LlmAgent = {
    val weather = LlmAgent(
      "weather_agent",
      description = "Answers questions about the weather in a city.",
      instruction =
        "Use get_weather to answer weather questions, in one sentence. For anything else, transfer back to travel_desk.",
      tools = List(weatherTool),
      outputKey = Some("last_forecast")
    )
    // An agent used as a tool runs on its own, outside the desk's tree, so it needs its own model.
    val copywriter = LlmAgent(
      "copywriter",
      model = Some(llm),
      description = "Writes a one-line travel tagline for a city.",
      instruction = "Write one catchy tagline, nothing else."
    )
    val desk = LlmAgent(
      "travel_desk",
      model = Some(llm),
      description = "Front desk of a travel agency.",
      instruction = "Help the traveller. Last forecast given: {last_forecast?}",
      subAgents = List(weather),
      tools = List(AgentTool(copywriter))
    )
    desk
  }

  private def desk(llm: BaseLlm): IO[Unit] =
    InMemoryRunner(deskAgent(llm), appName = "travel-desk").flatMap { runner =>
      runner.sessionService.createSession(runner.appName, "traveller").flatMap { session =>
        def loop: IO[Unit] =
          IO.print("\nyou> ") *> IO.readLine.flatMap { line =>
            if (line == null || line.trim.isEmpty) IO.unit
            else
              runner
                .runAsync("traveller", session.id, Content.user(line), RunConfig(streamingMode = StreamingMode.Sse))
                .evalMap { event =>
                  if (event.isPartial) IO.print(event.text)
                  else if (event.functionCalls.nonEmpty)
                    IO.println(s"\n  [${event.author} calls ${event.functionCalls.map(_.name).mkString(", ")}]")
                  else if (event.content.exists(_.text.nonEmpty)) IO.println(s"\n  (${event.author})")
                  else IO.unit
                }
                .compile
                .drain *> loop
          }
        IO.println("Travel desk. Ask about the weather or for a tagline; an empty line quits.") *> loop
      }
    }
}
