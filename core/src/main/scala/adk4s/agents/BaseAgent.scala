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

import adk4s.events.{Event, EventActions}
import adk4s.types.Content
import cats.effect.IO
import fs2.Stream

/**
 * An agent: something that turns an invocation into a stream of events. Ported from `BaseAgent`, with RxJava's
 * `Flowable<Event>` replaced by `fs2.Stream[IO, Event]`.
 *
 * Streams are pulled: an agent does not compute its next event until the runner has persisted the previous one, so
 * whatever an agent reads from the session already includes its own earlier events. Upstream needs an explicit barrier
 * (`PersistBarrier`) for that; here it falls out of the pull model.
 *
 * To write a custom agent, implement [[runAsyncImpl]]. Callers use [[runAsync]], which adds the callbacks.
 */
trait BaseAgent {
  def name: String
  def description: String
  def subAgents: List[BaseAgent]
  def beforeAgentCallbacks: List[Callbacks.BeforeAgent]
  def afterAgentCallbacks: List[Callbacks.AfterAgent]

  /** The agent's own behaviour. `ctx.agent` is this agent. */
  protected def runAsyncImpl(ctx: InvocationContext): Stream[IO, Event]

  /**
   * Runs the agent inside `parent`'s invocation: before-agent callbacks (plugins first), the agent itself, then
   * after-agent callbacks. A before-agent callback that returns content replaces the agent's run and ends the
   * invocation for this agent, as upstream. The whole run is one `invoke_agent` span.
   */
  final def runAsync(parent: InvocationContext): Stream[IO, Event] =
    Stream.eval(parent.forAgent(this)).flatMap { ctx =>
      val before = Stream.eval(BaseAgent.agentCallbacks(this, ctx, before = true)).flatMap(Stream.emits)
      val after  = Stream.eval(BaseAgent.agentCallbacks(this, ctx, before = false)).flatMap(Stream.emits)
      val main   = runAsyncImpl(ctx) ++ BaseAgent.unlessEnded(ctx)(after)
      ctx.telemetry.invokeAgent(ctx)(before ++ BaseAgent.unlessEnded(ctx)(main))
    }

  /** The agent named `name` among this agent's descendants. */
  def findSubAgent(name: String): Option[BaseAgent] =
    subAgents.iterator.map(a => if (a.name == name) Some(a) else a.findSubAgent(name)).collectFirst { case Some(a) =>
      a
    }

  /** This agent or one of its descendants. */
  def findAgent(name: String): Option[BaseAgent] = if (this.name == name) Some(this) else findSubAgent(name)
}

object BaseAgent {

  private[agents] def unlessEnded(ctx: InvocationContext)(s: Stream[IO, Event]): Stream[IO, Event] =
    Stream.eval(ctx.endInvocation).flatMap(ended => if (ended) Stream.empty else s)

  /**
   * Runs the before- or after-agent callbacks: plugins first, then the agent's own. Returns the event they produce:
   * their content if one returned some, else a bare event carrying their state changes, else nothing.
   */
  private def agentCallbacks(agent: BaseAgent, ctx: InvocationContext, before: Boolean): IO[List[Event]] = {
    val own = if (before) agent.beforeAgentCallbacks else agent.afterAgentCallbacks
    if (own.isEmpty && ctx.plugins.isEmpty) IO.pure(Nil)
    else
      CallbackContext.create(ctx).flatMap { cb =>
        val plugin = if (before) ctx.plugins.beforeAgent(agent, cb) else ctx.plugins.afterAgent(agent, cb)
        Callbacks.firstSome(plugin :: own.map(_(cb))).flatMap { content =>
          cb.actions.flatMap { actions =>
            content match {
              case Some(c) =>
                IO.whenA(before)(ctx.setEndInvocation) *> ctx.newEvent(Some(c), actions).map(List(_))
              case None if actions.stateDelta.nonEmpty || actions.artifactDelta.nonEmpty =>
                ctx.newEvent(None, actions).map(List(_))
              case None => IO.pure(Nil)
            }
          }
        }
      }
  }

  /** An event with `content` from `ctx.agent`, for agents that answer without a model. */
  def reply(ctx: InvocationContext, content: Content, actions: EventActions = EventActions.empty): IO[Event] =
    ctx.newEvent(Some(content), actions)
}
