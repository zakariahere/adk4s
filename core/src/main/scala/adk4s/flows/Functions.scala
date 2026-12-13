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

package adk4s.flows

import adk4s.agents.{Callbacks, InvocationContext, LlmAgent}
import adk4s.events.{Event, EventActions}
import adk4s.tools.{BaseTool, ToolContext}
import adk4s.types._
import cats.effect.IO
import cats.effect.std.UUIDGen
import cats.syntax.all._
import io.circe.{Json, JsonObject}

/** Runs the function calls of a model response. Ported from `Functions`. */
object Functions {

  val ClientFunctionCallIdPrefix = "adk-"

  /** Gives an id to every call that has none, so that its response can be matched to it. */
  def populateClientFunctionCallIds(event: Event): IO[Event] =
    event.content match {
      case Some(content) if content.parts.exists(_.functionCall.exists(_.id.forall(_.isEmpty))) =>
        content.parts
          .traverse { part =>
            part.functionCall match {
              case Some(call) if call.id.forall(_.isEmpty) =>
                UUIDGen[IO].randomUUID
                  .map(u => part.copy(functionCall = Some(call.copy(id = Some(s"$ClientFunctionCallIdPrefix$u")))))
              case _ => IO.pure(part)
            }
          }
          .map(parts => event.copy(content = Some(content.copy(parts = parts))))
      case _ => IO.pure(event)
    }

  /** The ids of the calls in `event` that go to long-running tools. */
  def longRunningCallIds(event: Event, tools: Map[String, BaseTool]): Set[String] =
    event.functionCalls.collect {
      case FunctionCall(Some(id), name, _) if tools.get(name).exists(_.isLongRunning) => id
    }.toSet

  /**
   * Runs the calls of `callEvent` concurrently and returns one event with all their responses, in call order. A
   * long-running tool that returns nothing yet contributes no response.
   *
   * A call to an unknown tool gets an error response, so that the model can correct itself. (Upstream Java skips such a
   * call and Python raises; either leaves the conversation in a state that most models reject.)
   */
  def handleFunctionCalls(
      ctx: InvocationContext,
      agent: LlmAgent,
      callEvent: Event,
      tools: Map[String, BaseTool]
  ): IO[Option[Event]] =
    callEvent.functionCalls
      .parTraverse(call => callTool(ctx, agent, call, tools))
      .flatMap(results => mergeResponses(ctx, results.flatten))
      .flatTap(_.traverse_(e => IO.whenA(e.actions.endInvocation.contains(true))(ctx.setEndInvocation)))

  private def callTool(
      ctx: InvocationContext,
      agent: LlmAgent,
      call: FunctionCall,
      tools: Map[String, BaseTool]
  ): IO[Option[(Part, EventActions)]] =
    tools.get(call.name) match {
      case None =>
        val available = tools.keys.toList.sorted.mkString(", ")
        val error     = JsonObject(
          "error" -> Json.fromString(s"Tool '${call.name}' not found. Available tools: $available.")
        )
        IO.pure(Some((Part(functionResponse = Some(FunctionResponse(call.id, call.name, error))), EventActions.empty)))
      case Some(tool) =>
        val response = (r: Option[(Part, EventActions)]) => r.flatMap(_._1.functionResponse).map(_.response)
        ctx.telemetry.executeTool(ctx, tool, call)(response)(ToolContext.create(ctx, call.id).flatMap { tc =>
          val args   = call.args
          val before = Callbacks.firstSome(
            ctx.plugins.beforeTool(tool, args, tc) :: agent.beforeToolCallbacks.map(_(tool, args, tc))
          )
          val run = tool.runAsync(args, tc).handleErrorWith { error =>
            Callbacks
              .firstSome(
                ctx.plugins.onToolError(tool, args, tc, error) :: agent.onToolErrorCallbacks
                  .map(_(tool, args, tc, error))
              )
              .flatMap(IO.fromOption(_)(error))
          }
          before.flatMap(_.fold(run)(IO.pure)).flatMap { initial =>
            val after = Callbacks.firstSome(
              ctx.plugins.afterTool(tool, args, tc, initial) :: agent.afterToolCallbacks.map(_(tool, args, tc, initial))
            )
            after.map(_.getOrElse(initial)).flatMap { result =>
              if (tool.isLongRunning && result.isEmpty) IO.pure(None)
              else
                tc.actions.map { actions =>
                  Some((Part(functionResponse = Some(FunctionResponse(call.id, tool.name, result))), actions))
                }
            }
          }
        })
    }

  private def mergeResponses(ctx: InvocationContext, responses: List[(Part, EventActions)]): IO[Option[Event]] =
    if (responses.isEmpty) IO.pure(None)
    else {
      val actions = responses.map(_._2).foldLeft(EventActions.empty)(_ merge _)
      ctx.newEvent(Some(Content(Some(Role.User), responses.map(_._1))), actions).map(Some(_))
    }
}
