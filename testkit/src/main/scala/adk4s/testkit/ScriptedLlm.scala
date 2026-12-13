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

package adk4s.testkit

import adk4s.models.{BaseLlm, LlmRequest, LlmResponse}
import adk4s.types._
import cats.effect.{IO, Ref}
import fs2.Stream
import io.circe.JsonObject

/**
 * A model that answers each call with the next scripted reply and records every request it receives. For testing agents
 * with no network and no key.
 *
 * {{{
 * for {
 *   llm    <- ScriptedLlm.of(Replies.call("get_weather", JsonObject("city" -> "Paris".asJson)), Replies.text("Sunny."))
 *   runner <- InMemoryRunner(LlmAgent("weather", model = Some(llm), tools = List(weatherTool)))
 *   ...
 *   sent   <- llm.requests
 * } yield ...
 * }}}
 *
 * A reply is a list of responses: one for a plain call, several (partial chunks then a final one) to imitate streaming.
 * A `Left` fails the call.
 */
final class ScriptedLlm private (
    val model: String,
    script: Ref[IO, List[Either[Throwable, List[LlmResponse]]]],
    seen: Ref[IO, Vector[LlmRequest]]
) extends BaseLlm {

  def generateContent(request: LlmRequest, stream: Boolean): Stream[IO, LlmResponse] =
    Stream
      .eval(seen.update(_ :+ request) *> script.modify {
        case head :: tail => (tail, Some(head))
        case Nil          => (Nil, None)
      })
      .flatMap {
        case Some(Right(responses)) =>
          Stream.emits(if (stream) responses else responses.filterNot(_.partial.contains(true)))
        case Some(Left(error)) => Stream.raiseError[IO](error)
        case None              =>
          Stream.raiseError[IO](
            new IllegalStateException(s"ScriptedLlm has no reply left for request #${request.contents.size}")
          )
      }

  /** Every request received so far, in order. */
  def requests: IO[Vector[LlmRequest]] = seen.get

  /** How many scripted replies have not been used. */
  def remaining: IO[Int] = script.get.map(_.size)
}

object ScriptedLlm {

  def of(replies: LlmResponse*): IO[ScriptedLlm] = streamed(replies.map(List(_)): _*)

  def streamed(replies: List[LlmResponse]*): IO[ScriptedLlm] = scripted(replies.map(Right(_)): _*)

  def scripted(steps: Either[Throwable, List[LlmResponse]]*): IO[ScriptedLlm] =
    for {
      script <- Ref.of[IO, List[Either[Throwable, List[LlmResponse]]]](steps.toList)
      seen   <- Ref.of[IO, Vector[LlmRequest]](Vector.empty)
    } yield new ScriptedLlm("scripted-model", script, seen)
}

/** Builders for scripted model replies. */
object Replies {

  def text(value: String): LlmResponse = LlmResponse(content = Some(Content.model(value)))

  def call(name: String, args: JsonObject = JsonObject.empty, id: Option[String] = None): LlmResponse =
    calls((name, args, id))

  def calls(cs: (String, JsonObject, Option[String])*): LlmResponse =
    LlmResponse(content =
      Some(Content(Some(Role.Model), cs.toList.map { case (n, a, id) => Part.functionCall(n, a, id) }))
    )

  def transfer(agentName: String): LlmResponse =
    call("transfer_to_agent", JsonObject("agent_name" -> io.circe.Json.fromString(agentName)))

  /** A streamed text reply: one partial response per chunk, then the complete one. */
  def chunks(pieces: String*): List[LlmResponse] =
    pieces.toList.map(p => LlmResponse(content = Some(Content.model(p)), partial = Some(true))) :+ text(pieces.mkString)
}
