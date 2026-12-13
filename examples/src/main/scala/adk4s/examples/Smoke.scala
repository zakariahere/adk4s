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

import adk4s.agents.{RunConfig, StreamingMode}
import adk4s.openai.{OpenAiConfig, OpenAiLlm}
import adk4s.runner.InMemoryRunner
import adk4s.types.Content
import cats.effect.{ExitCode, IO, IOApp}
import cats.syntax.all._

/**
 * A scripted, non-interactive conversation with the TravelDesk agents on an OpenAI-compatible server, printing every
 * event: a quick end-to-end check of a model.
 *
 * `sbt "examples/runMain adk4s.examples.Smoke http://127.0.0.1:8080/v1 my-model @messages.txt"`
 */
object Smoke extends IOApp {

  def run(args: List[String]): IO[ExitCode] =
    args match {
      case baseUrl :: model :: rawMessages if rawMessages.nonEmpty =>
        // `@file` reads one message per line, which avoids shell quoting.
        val messages = rawMessages.flatMap { m =>
          if (m.startsWith("@")) scala.io.Source.fromFile(m.drop(1), "UTF-8").getLines().filter(_.trim.nonEmpty).toList
          else List(m)
        }
        OpenAiLlm.resource(OpenAiConfig.compatible(baseUrl), model).use { llm =>
          for {
            runner  <- InMemoryRunner(TravelDesk.deskAgent(llm), appName = "smoke")
            session <- runner.sessionService.createSession(runner.appName, "u")
            _       <- messages.traverse_ { message =>
              IO.println(s"\n>>> $message") *>
                runner
                  .runAsync("u", session.id, Content.user(message), RunConfig(streamingMode = StreamingMode.Sse))
                  .evalMap { e =>
                    if (e.isPartial) IO.unit
                    else {
                      val parts = e.content.toList.flatMap(_.parts).map { p =>
                        if (p.isThought) s"(thought: ${p.text.getOrElse("").length} chars)"
                        else
                          p.functionCall
                            .map(c =>
                              s"CALL ${c.name}(${io.circe.Json.fromJsonObject(c.args).noSpaces}) id=${c.id.getOrElse("")}"
                            )
                            .orElse(
                              p.functionResponse
                                .map(r => s"RESPONSE ${r.name} -> ${io.circe.Json.fromJsonObject(r.response).noSpaces}")
                            )
                            .getOrElse(p.text.getOrElse(""))
                      }
                      val extras = List(
                        e.actions.transferToAgent.map(t => s"transfer->$t"),
                        Option.when(e.actions.stateDelta.nonEmpty)(s"state=${e.actions.stateDelta.keys.mkString(",")}"),
                        e.errorCode.map(c => s"error=$c"),
                        e.usageMetadata.flatMap(_.totalTokenCount).map(t => s"tokens=$t")
                      ).flatten
                      IO.println(s"[${e.author}] ${parts.mkString(" | ")} ${extras.mkString(" ")}")
                    }
                  }
                  .compile
                  .drain
            }
          } yield ExitCode.Success
        }
      case _ => IO.println("usage: Smoke <baseUrl> <model> <message>...").as(ExitCode(2))
    }
}
