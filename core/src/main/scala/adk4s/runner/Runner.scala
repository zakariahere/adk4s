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

package adk4s.runner

import adk4s.agents._
import adk4s.artifacts.{BaseArtifactService, InMemoryArtifactService}
import adk4s.events.{Event, EventActions}
import adk4s.memory.{BaseMemoryService, InMemoryMemoryService}
import adk4s.plugins.{BasePlugin, PluginManager}
import adk4s.sessions._
import adk4s.telemetry.Telemetry
import adk4s.types.{Content, Role}
import cats.effect.std.UUIDGen
import cats.effect.{Clock, IO, Ref}
import cats.syntax.all._
import fs2.Stream
import io.circe.Json

/**
 * Runs an agent tree against stored sessions. Ported from `Runner`.
 *
 * One call to [[runAsync]] is one invocation: the user's message is appended to the session, the agent that should
 * answer is found, and its events are persisted (all but partial ones) as the caller pulls them.
 */
final class Runner(
    val appName: String,
    val agent: BaseAgent,
    val sessionService: BaseSessionService,
    val artifactService: Option[BaseArtifactService] = None,
    val memoryService: Option[BaseMemoryService] = None,
    val plugins: List[BasePlugin] = Nil,
    val telemetry: Telemetry = Telemetry.noop
) {

  private val pluginManager = PluginManager(plugins)
  private val services      = Services(sessionService, artifactService, memoryService, pluginManager, telemetry)

  /**
   * Sends `newMessage` from `userId` in `sessionId` and streams the agents' events.
   *
   * @param stateDelta
   *   state changes recorded with the user's message
   */
  def runAsync(
      userId: String,
      sessionId: String,
      newMessage: Content,
      runConfig: RunConfig = RunConfig.default,
      stateDelta: Map[String, Json] = Map.empty
  ): Stream[IO, Event] = runWith(userId, sessionId, newMessage, runConfig, stateDelta, None)

  /** A run inside another invocation (an agent used as a tool), counting its model calls in `llmCalls`. */
  private[adk4s] def runNested(
      userId: String,
      sessionId: String,
      newMessage: Content,
      runConfig: RunConfig,
      llmCalls: Ref[IO, Int]
  ): Stream[IO, Event] = runWith(userId, sessionId, newMessage, runConfig, Map.empty, Some(llmCalls))

  private def runWith(
      userId: String,
      sessionId: String,
      newMessage: Content,
      runConfig: RunConfig,
      stateDelta: Map[String, Json],
      llmCalls: Option[Ref[IO, Int]]
  ): Stream[IO, Event] =
    telemetry.invocation { span =>
      Stream
        .eval(prepare(userId, sessionId, newMessage, runConfig, stateDelta, llmCalls))
        .evalTap(ctx => span.addAttributes(telemetry.invocationAttributes(ctx)))
        .flatMap(ctx => invoke(ctx))
    }

  private def invoke(ctx: InvocationContext): Stream[IO, Event] =
    Stream.eval(pluginManager.beforeRun(ctx)).flatMap {
      case Some(content) =>
        Stream.eval(
          ctx.newEvent.map(_.copy(author = Role.Model, content = Some(content))).flatTap(Runner.append(ctx, _))
        )
      case None =>
        ctx.agent
          .runAsync(ctx)
          .evalMap { event =>
            Runner.append(ctx, event) *> pluginManager.onEvent(ctx, event).map(_.getOrElse(event))
          } ++ Stream.exec(pluginManager.afterRun(ctx))
    }

  /** Runs to the end and returns every event. */
  def run(
      userId: String,
      sessionId: String,
      newMessage: Content,
      runConfig: RunConfig = RunConfig.default
  ): IO[List[Event]] =
    runAsync(userId, sessionId, newMessage, runConfig).compile.toList

  private def prepare(
      userId: String,
      sessionId: String,
      newMessage: Content,
      runConfig: RunConfig,
      stateDelta: Map[String, Json],
      sharedLlmCalls: Option[Ref[IO, Int]]
  ): IO[InvocationContext] =
    for {
      tree    <- IO.fromEither(AgentTree(agent).left.map(new IllegalArgumentException(_)))
      session <- sessionService
        .getSession(appName, userId, sessionId)
        .flatMap(
          IO.fromOption(_)(SessionNotFound(appName, userId, sessionId))
        )
      invocationId <- UUIDGen[IO].randomUUID.map(u => s"e-$u")
      sessionRef   <- Ref.of[IO, Session](session)
      ended        <- Ref.of[IO, Boolean](false)
      llmCalls     <- sharedLlmCalls.fold(Ref.of[IO, Int](0))(IO.pure)
      base = InvocationContext(
        invocationId = invocationId,
        agent = agent,
        tree = tree,
        appName = appName,
        userId = userId,
        sessionId = sessionId,
        branch = None,
        userContent = Some(newMessage),
        runConfig = runConfig,
        services = services,
        sessionRef = sessionRef,
        endInvocationRef = ended,
        llmCallsRef = llmCalls
      )
      message   <- pluginManager.onUserMessage(base, newMessage).map(_.getOrElse(newMessage))
      userEvent <- (UUIDGen[IO].randomUUID, Clock[IO].realTime).tupled.map { case (id, now) =>
        Event(
          id = id.toString,
          invocationId = invocationId,
          author = Role.User,
          content = Some(message),
          actions = EventActions(stateDelta = stateDelta),
          timestamp = now.toMillis
        )
      }
      _       <- Runner.append(base, userEvent)
      current <- sessionRef.get
    } yield base.copy(agent = Runner.findAgentToRun(current, tree), userContent = Some(message))
}

object Runner {

  /**
   * Persists `event` and makes the stored session the live one, keeping the `temp:` state of the invocation, which the
   * session service does not store.
   */
  private[adk4s] def append(ctx: InvocationContext, event: Event): IO[Unit] =
    if (event.isPartial) IO.unit
    else
      for {
        current <- ctx.sessionRef.get
        stored  <- ctx.sessionService.appendEvent(current, event)
        temp = State.applyDelta(
          current.state.filter(_._1.startsWith(State.TempPrefix)),
          event.actions.stateDelta.filter(_._1.startsWith(State.TempPrefix))
        )
        _ <- ctx.sessionRef.set(stored.copy(state = stored.state ++ temp))
      } yield ()

  /**
   * The agent that should answer the latest message. Ported from `Runner.findAgentToRun`: the agent whose call a
   * function response answers; else the latest agent to speak, if the conversation can come back to it from the root
   * (every agent on the way is an `LlmAgent` that allows transfer to its parent); else the root.
   */
  def findAgentToRun(session: Session, tree: AgentTree): BaseAgent = {
    val events         = session.events
    val answeredCaller = events.lastOption.filter(_.functionResponses.nonEmpty).flatMap { last =>
      val ids = last.functionResponses.flatMap(_.id).toSet
      events.reverseIterator
        .drop(1)
        .find(_.functionCalls.exists(_.id.exists(ids.contains)))
        .flatMap(e => tree.find(e.author))
    }
    answeredCaller.getOrElse {
      events.reverseIterator
        .filter(_.author != Role.User)
        .map(e => tree.find(e.author))
        .collectFirst {
          case Some(a) if a eq tree.root                  => a
          case Some(a) if transferableAcrossTree(a, tree) => a
        }
        .getOrElse(tree.root)
    }
  }

  private def transferableAcrossTree(agent: BaseAgent, tree: AgentTree): Boolean =
    tree.lineage(agent).forall {
      case a: LlmAgent => !a.disallowTransferToParent
      case _           => false
    }
}

/**
 * A runner with in-memory session, artifact and memory services, for tests and local runs. Ported from
 * `InMemoryRunner`.
 */
object InMemoryRunner {
  def apply(
      agent: BaseAgent,
      appName: String = "InMemoryRunner",
      plugins: List[BasePlugin] = Nil,
      telemetry: Telemetry = Telemetry.noop
  ): IO[Runner] =
    for {
      sessions  <- InMemorySessionService.create
      artifacts <- InMemoryArtifactService.create
      memory    <- InMemoryMemoryService.create
    } yield new Runner(appName, agent, sessions, Some(artifacts), Some(memory), plugins, telemetry)
}
