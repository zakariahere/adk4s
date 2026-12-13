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
import cats.effect.std.Queue
import cats.effect.{Deferred, IO, Ref}
import cats.syntax.all._
import fs2.Stream

/** Runs its sub-agents one after the other, in the same branch. Ported from `SequentialAgent`. */
final case class SequentialAgent(
    name: String,
    subAgents: List[BaseAgent],
    description: String = "",
    beforeAgentCallbacks: List[Callbacks.BeforeAgent] = Nil,
    afterAgentCallbacks: List[Callbacks.AfterAgent] = Nil
) extends BaseAgent {

  protected def runAsyncImpl(ctx: InvocationContext): Stream[IO, Event] =
    Stream.emits(subAgents).flatMap(_.runAsync(ctx))
}

/**
 * Runs its sub-agents concurrently, each in its own branch (`parent.child`), so that they do not see each other's
 * events. Ported from `ParallelAgent`.
 *
 * Their events are interleaved as they come. Each sub-agent waits until its previous event has been consumed (and so
 * persisted by the runner) before it goes on, as Python ADK's `_merge_agent_run` does.
 */
final case class ParallelAgent(
    name: String,
    subAgents: List[BaseAgent],
    description: String = "",
    beforeAgentCallbacks: List[Callbacks.BeforeAgent] = Nil,
    afterAgentCallbacks: List[Callbacks.AfterAgent] = Nil
) extends BaseAgent {

  protected def runAsyncImpl(ctx: InvocationContext): Stream[IO, Event] = {
    val branches = subAgents.map { sub =>
      val branch = ctx.branch.fold(s"$name.${sub.name}")(b => s"$b.${sub.name}")
      sub.runAsync(ctx.copy(branch = Some(branch)))
    }
    ParallelAgent.mergeAcknowledged(branches)
  }
}

object ParallelAgent {

  /**
   * Interleaves `streams`, letting each one go on only after the consumer has pulled past its last element. The first
   * failure fails the merged stream and cancels the others.
   */
  def mergeAcknowledged[A](streams: List[Stream[IO, A]]): Stream[IO, A] =
    if (streams.isEmpty) Stream.empty
    else
      Stream.eval(Queue.unbounded[IO, Option[(A, Deferred[IO, Unit])]]).flatMap { queue =>
        Stream.eval(Ref.of[IO, Int](streams.size)).flatMap { remaining =>
          val producers = Stream
            .emits(streams)
            .map { s =>
              s.evalMap(a => Deferred[IO, Unit].flatMap(ack => queue.offer(Some((a, ack))) *> ack.get))
                .onFinalize(remaining.updateAndGet(_ - 1).flatMap(n => IO.whenA(n == 0)(queue.offer(None))))
            }
            .parJoinUnbounded
          Stream
            .fromQueueNoneTerminated(queue)
            .flatMap { case (a, ack) => Stream.emit(a) ++ Stream.exec(ack.complete(()).void) }
            .concurrently(producers)
        }
      }
}

/**
 * Runs its sub-agents in order, again and again, until one escalates (`actions.escalate`) or `maxIterations` is
 * reached. Ported from `LoopAgent`.
 */
final case class LoopAgent(
    name: String,
    subAgents: List[BaseAgent],
    maxIterations: Option[Int] = None,
    description: String = "",
    beforeAgentCallbacks: List[Callbacks.BeforeAgent] = Nil,
    afterAgentCallbacks: List[Callbacks.AfterAgent] = Nil
) extends BaseAgent {

  protected def runAsyncImpl(ctx: InvocationContext): Stream[IO, Event] = {
    def subAgentsFrom(remaining: List[BaseAgent], iteration: Int): Stream[IO, Event] =
      remaining match {
        case Nil         => iterate(iteration + 1)
        case sub :: rest =>
          Stream.eval(Ref.of[IO, Boolean](false)).flatMap { escalated =>
            sub.runAsync(ctx).evalTap(e => IO.whenA(e.actions.escalate.contains(true))(escalated.set(true))) ++
              Stream.eval((escalated.get, ctx.endInvocation).tupled).flatMap { case (esc, ended) =>
                if (esc || ended) Stream.empty else subAgentsFrom(rest, iteration)
              }
          }
      }
    def iterate(iteration: Int): Stream[IO, Event] =
      if (maxIterations.exists(iteration >= _) || subAgents.isEmpty) Stream.empty
      else subAgentsFrom(subAgents, iteration)
    iterate(0)
  }
}
