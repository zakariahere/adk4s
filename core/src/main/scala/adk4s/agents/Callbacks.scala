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

package adk4s.agents

import adk4s.models.{LlmRequest, LlmResponse}
import adk4s.tools.{BaseTool, ToolContext}
import adk4s.types.Content
import cats.effect.IO
import io.circe.JsonObject

/**
 * What a before-model callback decides. Upstream hands callbacks a mutable request builder and lets them return a
 * response; here a callback returns the (possibly changed) request to go on with, or the response to use instead of
 * calling the model.
 */
sealed trait ModelCall extends Product with Serializable
object ModelCall {
  final case class Proceed(request: LlmRequest)   extends ModelCall
  final case class Respond(response: LlmResponse) extends ModelCall

  def proceed(request: LlmRequest): IO[ModelCall]   = IO.pure(Proceed(request))
  def respond(response: LlmResponse): IO[ModelCall] = IO.pure(Respond(response))
}

/**
 * Callback signatures. Ported from `Callbacks`. In every list the first callback that returns a value wins and the rest
 * are skipped; plugin callbacks run before agent callbacks and win over them.
 */
object Callbacks {

  /** A `Some` skips the agent: its content becomes the agent's only event. */
  type BeforeAgent = CallbackContext => IO[Option[Content]]

  /** A `Some` is emitted as an extra event after the agent's own. */
  type AfterAgent = CallbackContext => IO[Option[Content]]

  type BeforeModel = (CallbackContext, LlmRequest) => IO[ModelCall]

  /** A `Some` replaces the model's response. */
  type AfterModel = (CallbackContext, LlmResponse) => IO[Option[LlmResponse]]

  /** A `Some` is used instead of failing the run. */
  type OnModelError = (CallbackContext, LlmRequest, Throwable) => IO[Option[LlmResponse]]

  /** A `Some` is used as the tool's result, and the tool does not run. */
  type BeforeTool = (BaseTool, JsonObject, ToolContext) => IO[Option[JsonObject]]

  /** A `Some` replaces the tool's result. */
  type AfterTool = (BaseTool, JsonObject, ToolContext, JsonObject) => IO[Option[JsonObject]]

  /** A `Some` is used as the result of the failed tool instead of failing the run. */
  type OnToolError = (BaseTool, JsonObject, ToolContext, Throwable) => IO[Option[JsonObject]]

  /** Runs `calls` in order and stops at the first `Some`. */
  def firstSome[A](calls: List[IO[Option[A]]]): IO[Option[A]] =
    calls match {
      case Nil          => IO.pure(None)
      case head :: tail => head.flatMap(_.fold(firstSome(tail))(a => IO.pure(Some(a))))
    }

  /** Threads a request through before-model steps until one responds. */
  def chainModelCalls(request: LlmRequest, steps: List[LlmRequest => IO[ModelCall]]): IO[ModelCall] =
    steps match {
      case Nil          => IO.pure(ModelCall.Proceed(request))
      case head :: tail =>
        head(request).flatMap {
          case ModelCall.Proceed(next) => chainModelCalls(next, tail)
          case respond                 => IO.pure(respond)
        }
    }
}
