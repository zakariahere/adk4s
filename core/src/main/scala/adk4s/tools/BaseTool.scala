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

package adk4s.tools

import adk4s.agents.{CallbackContext, InvocationContext, ReadonlyContext}
import adk4s.events.EventActions
import adk4s.memory.SearchMemoryResponse
import adk4s.models.LlmRequest
import adk4s.types.FunctionDeclaration
import cats.effect.{IO, Ref}
import io.circe.{Json, JsonObject}

import scala.annotation.nowarn

/** A tool a model can call. Ported from `BaseTool`. */
trait BaseTool {
  def name: String
  def description: String

  /**
   * A long-running tool returns at once (an empty result means "pending") and its real response arrives later, as a
   * function response the application sends in a new user message.
   */
  def isLongRunning: Boolean = false

  /** What the model is told about the tool. `None` for tools that only change the request. */
  def declaration: Option[FunctionDeclaration]

  /** Runs the tool. The result goes back to the model as the function response. */
  def runAsync(args: JsonObject, toolContext: ToolContext): IO[JsonObject]

  /** Adds the tool to an outgoing request. Override to change the request in other ways. */
  @nowarn("msg=never used|unused explicit parameter")
  def processLlmRequest(request: LlmRequest, toolContext: ToolContext): IO[LlmRequest] =
    IO.pure(request.appendTools(List(this)))
}

/** A group of tools resolved per request, e.g. from an MCP server. Ported from `BaseToolset`. */
trait BaseToolset {
  def getTools(ctx: ReadonlyContext): IO[List[BaseTool]]

  /** Changes the request before its tools are added, e.g. to add instructions. */
  @nowarn("msg=never used|unused explicit parameter")
  def processLlmRequest(request: LlmRequest, toolContext: ToolContext): IO[LlmRequest] = IO.pure(request)

  def close: IO[Unit] = IO.unit
}

/**
 * The context of a tool call: a [[adk4s.agents.CallbackContext]] that also knows the call id and can steer the flow
 * through its actions (transfer, escalate, skip summarization). Ported from `ToolContext`.
 */
final class ToolContext private (
    ictx: InvocationContext,
    actionsRef0: Ref[IO, EventActions],
    baseState: Map[String, Json],
    val functionCallId: Option[String]
) extends CallbackContext(ictx, actionsRef0, baseState) {

  /** Hands the conversation to another agent once this tool returns. */
  def transferToAgent(agentName: String): IO[Unit] = updateActions(_.copy(transferToAgent = Some(agentName)))

  /** Tells the enclosing loop agent to stop. */
  def escalate: IO[Unit] = updateActions(_.copy(escalate = Some(true)))

  /** Ends the turn with this tool's response instead of sending it back to the model. */
  def skipSummarization: IO[Unit] = updateActions(_.copy(skipSummarization = Some(true)))

  /** Ends the whole invocation after this tool. */
  def endInvocation: IO[Unit] = updateActions(_.copy(endInvocation = Some(true)))

  def searchMemory(query: String): IO[SearchMemoryResponse] =
    IO.fromOption(invocationContext.memoryService)(new IllegalStateException("Memory service is not available."))
      .flatMap(_.searchMemory(appName, userId, query))
}

object ToolContext {
  def create(ctx: InvocationContext, functionCallId: Option[String] = None): IO[ToolContext] =
    for {
      session <- ctx.session
      ref     <- Ref.of[IO, EventActions](EventActions.empty)
    } yield new ToolContext(ctx, ref, session.state, functionCallId)
}
