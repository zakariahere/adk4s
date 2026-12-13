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

package adk4s.plugins

import adk4s.agents.{BaseAgent, CallbackContext, Callbacks, InvocationContext, ModelCall}
import adk4s.events.Event
import adk4s.models.{LlmRequest, LlmResponse}
import adk4s.tools.{BaseTool, ToolContext}
import adk4s.types.Content
import cats.effect.IO
import cats.syntax.all._
import io.circe.JsonObject

import scala.annotation.nowarn

/**
 * Cross-cutting behaviour for every agent, model and tool of a runner: logging, policy, caching, guardrails. Ported
 * from `BasePlugin`. Every hook does nothing by default; a hook that returns a value short-circuits as the matching
 * agent callback does, and wins over the agents' own callbacks.
 */
@nowarn("msg=never used|unused explicit parameter") // the default hooks ignore their arguments
trait BasePlugin {
  def name: String

  /** A `Some` replaces the user's message. */
  def onUserMessage(ctx: InvocationContext, message: Content): IO[Option[Content]] = IO.pure(None)

  /** A `Some` ends the run before any agent runs, with that content as the reply. */
  def beforeRun(ctx: InvocationContext): IO[Option[Content]] = IO.pure(None)

  /** A `Some` replaces the event the caller sees (the session keeps the original). */
  def onEvent(ctx: InvocationContext, event: Event): IO[Option[Event]] = IO.pure(None)

  def afterRun(ctx: InvocationContext): IO[Unit] = IO.unit

  def beforeAgent(agent: BaseAgent, ctx: CallbackContext): IO[Option[Content]] = IO.pure(None)
  def afterAgent(agent: BaseAgent, ctx: CallbackContext): IO[Option[Content]]  = IO.pure(None)

  def beforeModel(ctx: CallbackContext, request: LlmRequest): IO[ModelCall]            = ModelCall.proceed(request)
  def afterModel(ctx: CallbackContext, response: LlmResponse): IO[Option[LlmResponse]] = IO.pure(None)
  def onModelError(ctx: CallbackContext, request: LlmRequest, error: Throwable): IO[Option[LlmResponse]] =
    IO.pure(None)

  def beforeTool(tool: BaseTool, args: JsonObject, ctx: ToolContext): IO[Option[JsonObject]] = IO.pure(None)
  def afterTool(tool: BaseTool, args: JsonObject, ctx: ToolContext, result: JsonObject): IO[Option[JsonObject]] =
    IO.pure(None)
  def onToolError(tool: BaseTool, args: JsonObject, ctx: ToolContext, error: Throwable): IO[Option[JsonObject]] =
    IO.pure(None)

  def close: IO[Unit] = IO.unit
}

/** Runs the plugins of a runner in order. Ported from `PluginManager`. */
final case class PluginManager(plugins: List[BasePlugin]) {
  import Callbacks.firstSome

  def isEmpty: Boolean = plugins.isEmpty

  def onUserMessage(ctx: InvocationContext, message: Content): IO[Option[Content]] =
    firstSome(plugins.map(_.onUserMessage(ctx, message)))

  def beforeRun(ctx: InvocationContext): IO[Option[Content]] = firstSome(plugins.map(_.beforeRun(ctx)))

  def onEvent(ctx: InvocationContext, event: Event): IO[Option[Event]] = firstSome(plugins.map(_.onEvent(ctx, event)))

  def afterRun(ctx: InvocationContext): IO[Unit] = plugins.traverse_(_.afterRun(ctx))

  def beforeAgent(agent: BaseAgent, ctx: CallbackContext): IO[Option[Content]] =
    firstSome(plugins.map(_.beforeAgent(agent, ctx)))

  def afterAgent(agent: BaseAgent, ctx: CallbackContext): IO[Option[Content]] =
    firstSome(plugins.map(_.afterAgent(agent, ctx)))

  def beforeModel(ctx: CallbackContext, request: LlmRequest): IO[ModelCall] =
    Callbacks.chainModelCalls(request, plugins.map(p => (r: LlmRequest) => p.beforeModel(ctx, r)))

  def afterModel(ctx: CallbackContext, response: LlmResponse): IO[Option[LlmResponse]] =
    firstSome(plugins.map(_.afterModel(ctx, response)))

  def onModelError(ctx: CallbackContext, request: LlmRequest, error: Throwable): IO[Option[LlmResponse]] =
    firstSome(plugins.map(_.onModelError(ctx, request, error)))

  def beforeTool(tool: BaseTool, args: JsonObject, ctx: ToolContext): IO[Option[JsonObject]] =
    firstSome(plugins.map(_.beforeTool(tool, args, ctx)))

  def afterTool(tool: BaseTool, args: JsonObject, ctx: ToolContext, result: JsonObject): IO[Option[JsonObject]] =
    firstSome(plugins.map(_.afterTool(tool, args, ctx, result)))

  def onToolError(tool: BaseTool, args: JsonObject, ctx: ToolContext, error: Throwable): IO[Option[JsonObject]] =
    firstSome(plugins.map(_.onToolError(tool, args, ctx, error)))

  def close: IO[Unit] = plugins.traverse_(_.close.attempt.void)
}

object PluginManager {
  val empty: PluginManager = PluginManager(Nil)
}
