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

package adk4s.events

import adk4s.types._
import io.circe.{Json, JsonObject}

/**
 * What an event asks the runtime to do besides carrying content. Ported from `EventActions`.
 *
 * `stateDelta` holds the session-state writes of the event. A `Json.Null` value removes the key (upstream's
 * `removeStateByKey`); keys starting with `temp:` live only for the invocation and are never persisted.
 */
final case class EventActions(
    skipSummarization: Option[Boolean] = None,
    stateDelta: Map[String, Json] = Map.empty,
    artifactDelta: Map[String, Int] = Map.empty,
    transferToAgent: Option[String] = None,
    escalate: Option[Boolean] = None,
    requestedAuthConfigs: Map[String, JsonObject] = Map.empty,
    endInvocation: Option[Boolean] = None
) {

  /** `other` wins where both set a value, as upstream's `EventActions.Builder.merge`. */
  def merge(other: EventActions): EventActions =
    EventActions(
      skipSummarization = other.skipSummarization.orElse(skipSummarization),
      stateDelta = stateDelta ++ other.stateDelta,
      artifactDelta = artifactDelta ++ other.artifactDelta,
      transferToAgent = other.transferToAgent.orElse(transferToAgent),
      escalate = other.escalate.orElse(escalate),
      requestedAuthConfigs = requestedAuthConfigs ++ other.requestedAuthConfigs,
      endInvocation = other.endInvocation.orElse(endInvocation)
    )

  def isEmpty: Boolean = this == EventActions.empty
}

object EventActions {
  val empty: EventActions = EventActions()
}

/**
 * One entry of a session's history: a user message, a model reply, a tool response, or a state change. Ported from
 * `Event`, which extends the GenAI `LlmResponse` fields with identity, author, branch and actions.
 *
 * @param author
 *   `"user"` or the name of the agent that produced it
 * @param branch
 *   dot-separated path of agent names (`parallel.child`), set when the event belongs to a parallel branch, so that
 *   sibling branches do not see each other's history
 * @param timestamp
 *   epoch milliseconds
 */
final case class Event(
    id: String,
    invocationId: String,
    author: String,
    content: Option[Content] = None,
    actions: EventActions = EventActions.empty,
    branch: Option[String] = None,
    timestamp: Long = 0L,
    longRunningToolIds: Set[String] = Set.empty,
    partial: Option[Boolean] = None,
    turnComplete: Option[Boolean] = None,
    errorCode: Option[String] = None,
    errorMessage: Option[String] = None,
    interrupted: Option[Boolean] = None,
    finishReason: Option[String] = None,
    usageMetadata: Option[UsageMetadata] = None,
    modelVersion: Option[String] = None,
    customMetadata: JsonObject = JsonObject.empty
) {

  def functionCalls: List[FunctionCall]         = content.toList.flatMap(_.functionCalls)
  def functionResponses: List[FunctionResponse] = content.toList.flatMap(_.functionResponses)

  def isPartial: Boolean = partial.contains(true)

  /** The text of the event, without thoughts. Empty when there is none. */
  def text: String = content.fold("")(_.text)

  /** Whether a long-running tool this event called is still waiting for its response. */
  def hasPendingLongRunningToolCall: Boolean =
    longRunningToolIds.nonEmpty && functionCalls.exists(_.id.exists(longRunningToolIds.contains))

  /**
   * Whether this event ends the agent's turn: no more model calls follow it. Mirrors `Event.finalResponse()` and
   * Python's `is_final_response`.
   */
  def isFinalResponse: Boolean =
    if (actions.skipSummarization.contains(true) || hasPendingLongRunningToolCall) true
    else if (errorCode.isDefined && !isPartial && functionCalls.isEmpty) true
    else functionCalls.isEmpty && functionResponses.isEmpty && !isPartial
}
