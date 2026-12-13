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

import adk4s.events.Event
import adk4s.flows.LlmFlow
import adk4s.models.BaseLlm
import adk4s.tools.{BaseTool, BaseToolset}
import adk4s.types.GenerateContentConfig
import cats.effect.IO
import fs2.Stream
import io.circe.Json
import io.circe.parser.parse

/** Which history an [[LlmAgent]] sends to its model. Ported from `LlmAgent.IncludeContents`. */
sealed trait IncludeContents extends Product with Serializable
object IncludeContents {

  /** The session's history, filtered to this agent's branch. */
  case object Default extends IncludeContents

  /** Only the current turn: from the latest user message or other agent's reply. */
  case object None extends IncludeContents
}

/**
 * An agent backed by a model. Ported from `LlmAgent`.
 *
 * @param model
 *   the model; when empty the nearest ancestor `LlmAgent`'s model is used
 * @param instruction
 *   the system instruction. `{key}` is replaced with the state value, `{key?}` with it or nothing, and
 *   `{artifact.name}` with the artifact's text
 * @param instructionProvider
 *   computes the instruction instead, with no placeholder substitution
 * @param globalInstruction
 *   on the root agent, an instruction every agent of the tree receives
 * @param inputSchema
 *   when the agent is used as a tool, the JSON Schema of its arguments
 * @param outputSchema
 *   a JSON Schema the model's reply must follow
 * @param outputKey
 *   the state key the agent's final reply is saved under (parsed as JSON when there is an output schema)
 */
final case class LlmAgent(
    name: String,
    model: Option[BaseLlm] = None,
    description: String = "",
    instruction: String = "",
    instructionProvider: Option[ReadonlyContext => IO[String]] = None,
    globalInstruction: String = "",
    tools: List[BaseTool] = Nil,
    toolsets: List[BaseToolset] = Nil,
    subAgents: List[BaseAgent] = Nil,
    generateContentConfig: GenerateContentConfig = GenerateContentConfig.empty,
    includeContents: IncludeContents = IncludeContents.Default,
    inputSchema: Option[Json] = None,
    outputSchema: Option[Json] = None,
    outputKey: Option[String] = None,
    disallowTransferToParent: Boolean = false,
    disallowTransferToPeers: Boolean = false,
    beforeAgentCallbacks: List[Callbacks.BeforeAgent] = Nil,
    afterAgentCallbacks: List[Callbacks.AfterAgent] = Nil,
    beforeModelCallbacks: List[Callbacks.BeforeModel] = Nil,
    afterModelCallbacks: List[Callbacks.AfterModel] = Nil,
    onModelErrorCallbacks: List[Callbacks.OnModelError] = Nil,
    beforeToolCallbacks: List[Callbacks.BeforeTool] = Nil,
    afterToolCallbacks: List[Callbacks.AfterTool] = Nil,
    onToolErrorCallbacks: List[Callbacks.OnToolError] = Nil
) extends BaseAgent {

  def withModel(llm: BaseLlm): LlmAgent          = copy(model = Some(llm))
  def withInstruction(text: String): LlmAgent    = copy(instruction = text)
  def withDescription(text: String): LlmAgent    = copy(description = text)
  def withTools(more: BaseTool*): LlmAgent       = copy(tools = tools ++ more)
  def withToolsets(more: BaseToolset*): LlmAgent = copy(toolsets = toolsets ++ more)
  def withSubAgents(more: BaseAgent*): LlmAgent  = copy(subAgents = subAgents ++ more)
  def withOutputKey(key: String): LlmAgent       = copy(outputKey = Some(key))
  def withOutputSchema(schema: Json): LlmAgent   = copy(outputSchema = Some(schema))

  protected def runAsyncImpl(ctx: InvocationContext): Stream[IO, Event] =
    LlmFlow.run(ctx).map(saveOutputToState)

  /** The model of this agent, or of its nearest `LlmAgent` ancestor. */
  def resolvedModel(tree: AgentTree): Either[String, BaseLlm] =
    tree
      .lineage(this)
      .collectFirst { case a: LlmAgent if a.model.isDefined => a.model.get }
      .toRight(s"No model found for agent $name.")

  /** The agents this one may hand the conversation to. Ported from `LlmAgent.transferTargets`. */
  def transferTargets(tree: AgentTree): List[BaseAgent] =
    tree.parentOf(this) match {
      case Some(parent: LlmAgent) =>
        val toParent = if (disallowTransferToParent) Nil else List(parent)
        val peers    = if (disallowTransferToPeers) Nil else parent.subAgents.filterNot(_.name == name)
        subAgents ++ toParent ++ peers
      case _ => subAgents
    }

  /** Saves this agent's final text under `outputKey`. Ported from `LlmAgent.maybeSaveOutputToState`. */
  private def saveOutputToState(event: Event): Event =
    outputKey match {
      case Some(key) if event.author == name && event.isFinalResponse && event.content.exists(hasText) =>
        val text  = event.text
        val value = if (outputSchema.isDefined) parse(text).getOrElse(Json.fromString(text)) else Json.fromString(text)
        event.copy(actions = event.actions.copy(stateDelta = event.actions.stateDelta.updated(key, value)))
      case _ => event
    }

  private def hasText(c: adk4s.types.Content): Boolean = c.parts.exists(p => !p.isThought && p.text.isDefined)
}
