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

import adk4s.artifacts.BaseArtifactService
import adk4s.events.{Event, EventActions}
import adk4s.memory.BaseMemoryService
import adk4s.plugins.PluginManager
import adk4s.sessions.{BaseSessionService, Session}
import adk4s.telemetry.Telemetry
import adk4s.types.Content
import cats.effect.std.UUIDGen
import cats.effect.{Clock, IO, Ref}
import cats.syntax.all._
import io.circe.JsonObject

/** How a model's replies are delivered. Ported from `StreamingMode` (live/bidi streaming is not ported yet). */
sealed trait StreamingMode extends Product with Serializable
object StreamingMode {

  /** One complete reply per model call. */
  case object Off extends StreamingMode

  /** Partial replies as text arrives, then the complete one. */
  case object Sse extends StreamingMode
}

/** Settings of one run. Ported from `RunConfig`. */
final case class RunConfig(
    streamingMode: StreamingMode = StreamingMode.Off,
    maxLlmCalls: Int = 500,
    customMetadata: JsonObject = JsonObject.empty
)

object RunConfig {
  val default: RunConfig = RunConfig()
}

final class LlmCallsLimitExceeded(limit: Int)
    extends RuntimeException(s"Max number of LLM calls limit of $limit exceeded")

/** The services an invocation can reach. */
final case class Services(
    sessionService: BaseSessionService,
    artifactService: Option[BaseArtifactService] = None,
    memoryService: Option[BaseMemoryService] = None,
    plugins: PluginManager = PluginManager.empty,
    telemetry: Telemetry = Telemetry.noop
)

/**
 * Everything an agent needs while it runs one invocation. Ported from `InvocationContext`.
 *
 * Upstream mutates the context and the session in place. Here the context is an immutable value whose mutable parts are
 * explicit `Ref`s: the live session (replaced by the runner after each persisted event), the LLM-call counter (shared
 * by the whole invocation) and the end-invocation flag, which, as upstream, each agent copies from its parent when it
 * starts.
 */
final case class InvocationContext(
    invocationId: String,
    agent: BaseAgent,
    tree: AgentTree,
    appName: String,
    userId: String,
    sessionId: String,
    branch: Option[String],
    userContent: Option[Content],
    runConfig: RunConfig,
    services: Services,
    sessionRef: Ref[IO, Session],
    endInvocationRef: Ref[IO, Boolean],
    llmCallsRef: Ref[IO, Int]
) {

  def session: IO[Session]                         = sessionRef.get
  def endInvocation: IO[Boolean]                   = endInvocationRef.get
  def setEndInvocation: IO[Unit]                   = endInvocationRef.set(true)
  def sessionService: BaseSessionService           = services.sessionService
  def artifactService: Option[BaseArtifactService] = services.artifactService
  def memoryService: Option[BaseMemoryService]     = services.memoryService
  def plugins: PluginManager                       = services.plugins
  def telemetry: Telemetry                         = services.telemetry

  /** Counts a model call, and fails once `runConfig.maxLlmCalls` (when positive) is exceeded. */
  def incrementLlmCalls: IO[Unit] =
    llmCallsRef.updateAndGet(_ + 1).flatMap { n =>
      IO.raiseWhen(runConfig.maxLlmCalls > 0 && n > runConfig.maxLlmCalls)(
        new LlmCallsLimitExceeded(runConfig.maxLlmCalls)
      )
    }

  /** The context `next` runs in: same invocation, its own copy of the end-invocation flag. */
  def forAgent(next: BaseAgent): IO[InvocationContext] =
    endInvocation.flatMap(Ref.of[IO, Boolean]).map(flag => copy(agent = next, endInvocationRef = flag))

  def newId: IO[String] = UUIDGen[IO].randomUUID.map(_.toString)
  def now: IO[Long]     = Clock[IO].realTime.map(_.toMillis)

  /** A fresh event authored by the current agent on the current branch. */
  def newEvent: IO[Event] =
    (newId, now).mapN { (id, ts) =>
      Event(id = id, invocationId = invocationId, author = agent.name, branch = branch, timestamp = ts)
    }

  def newEvent(content: Option[Content], actions: EventActions): IO[Event] =
    newEvent.map(_.copy(content = content, actions = actions))
}
