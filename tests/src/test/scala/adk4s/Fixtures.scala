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

import adk4s.agents.{BaseAgent, RunConfig}
import adk4s.events.Event
import adk4s.plugins.BasePlugin
import adk4s.runner.{InMemoryRunner, Runner}
import adk4s.sessions.Session
import adk4s.tools.FunctionTool
import adk4s.types.{Content, Schema}
import cats.effect.{IO, Ref}
import io.circe.{Decoder, Json}

/** A runner with one session, and helpers to talk to it. */
final case class Harness(runner: Runner, sessionId: String) {
  val userId = "user-1"

  def send(text: String, config: RunConfig = RunConfig.default): IO[List[Event]] =
    runner.runAsync(userId, sessionId, Content.user(text), config).compile.toList

  def sendContent(content: Content): IO[List[Event]] = runner.runAsync(userId, sessionId, content).compile.toList

  def session: IO[Session] =
    runner.sessionService
      .getSession(runner.appName, userId, sessionId)
      .flatMap(IO.fromOption(_)(new Exception("no session")))
}

object Harness {
  def apply(agent: BaseAgent, plugins: List[BasePlugin] = Nil, state: Map[String, Json] = Map.empty): IO[Harness] =
    for {
      runner  <- InMemoryRunner(agent, appName = "test-app", plugins = plugins)
      session <- runner.sessionService.createSession("test-app", "user-1", state)
    } yield Harness(runner, session.id)
}

object Fixtures {

  final case class CityArgs(city: String)
  implicit val cityDecoder: Decoder[CityArgs] = Decoder.forProduct1("city")(CityArgs.apply)

  /** A weather tool that records the cities it was asked about. */
  def weatherTool(calls: Ref[IO, List[String]]): FunctionTool =
    FunctionTool[CityArgs, Json](
      "get_weather",
      "Returns the current weather in a city.",
      Schema.obj("city" -> Schema.string("The city"))("city")
    ) { args =>
      calls.update(_ :+ args.city).as(Json.obj("forecast" -> Json.fromString(s"Sunny in ${args.city}")))
    }
}
