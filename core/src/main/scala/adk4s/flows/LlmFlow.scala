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

import adk4s.agents._
import adk4s.events.Event
import adk4s.models.{LlmRequest, LlmResponse}
import cats.effect.{IO, Ref}
import cats.syntax.all._
import fs2.Stream

/**
 * The loop of an [[adk4s.agents.LlmAgent]]: build a request, call the model, run the tools it asks for, and go again
 * until the model gives a final answer. Ported from `BaseLlmFlow` with `SingleFlow`/`AutoFlow`: agent transfer is
 * offered whenever the agent has transfer targets.
 */
object LlmFlow {

  /** The request processors, in upstream order. Agent transfer only adds anything when there are targets. */
  val requestProcessors: List[RequestProcessor] =
    List(Basic, Instructions, Identity, Contents, AgentTransfer, ToolsProcessor)

  def run(ctx: InvocationContext): Stream[IO, Event] =
    ctx.agent match {
      case agent: LlmAgent => loop(ctx, agent)
      case other => Stream.raiseError[IO](new IllegalArgumentException(s"Agent ${other.name} is not an LlmAgent."))
    }

  /** Steps until the last event of a step is a final response, or a step produces nothing. */
  private def loop(ctx: InvocationContext, agent: LlmAgent): Stream[IO, Event] =
    Stream.eval(Ref.of[IO, Option[Event]](None)).flatMap { last =>
      runOneStep(ctx, agent).evalTap(e => last.set(Some(e))) ++
        Stream.eval(last.get).flatMap {
          case Some(e) if !e.isFinalResponse && !e.isPartial => loop(ctx, agent)
          case _                                             => Stream.empty
        }
    }

  private def preprocess(ctx: InvocationContext, agent: LlmAgent): IO[(LlmRequest, List[Event])] =
    requestProcessors.foldLeftM((LlmRequest(), List.empty[Event])) { case ((request, events), processor) =>
      processor.process(ctx, agent, request).map { case (next, more) => (next, events ++ more) }
    }

  /** Preprocessing, one model call, then its function calls and any transfer. Ported from `BaseLlmFlow.runOneStep`. */
  def runOneStep(ctx: InvocationContext, agent: LlmAgent): Stream[IO, Event] =
    Stream.eval(preprocess(ctx, agent)).flatMap { case (request, events) =>
      Stream.emits(events) ++ Stream.eval(ctx.endInvocation).flatMap { ended =>
        if (ended) Stream.empty
        else
          Stream.eval(ctx.incrementLlmCalls *> ctx.newEvent).flatMap(template => callLlm(ctx, agent, request, template))
      }
    }

  /**
   * Calls the model through the before/after/error model callbacks (plugins first). State written by those callbacks
   * goes into the actions of the model's event, as upstream. Chunks of one streamed reply share an id; the next reply
   * gets a new one.
   */
  private def callLlm(
      ctx: InvocationContext,
      agent: LlmAgent,
      request: LlmRequest,
      template: Event
  ): Stream[IO, Event] =
    Stream.eval(CallbackContext.create(ctx, template.actions)).flatMap { cb =>
      val before = Callbacks.chainModelCalls(
        request,
        ((r: LlmRequest) => ctx.plugins.beforeModel(cb, r)) :: agent.beforeModelCallbacks
          .map(f => (r: LlmRequest) => f(cb, r))
      )
      Stream.eval(before).flatMap {
        case ModelCall.Respond(response) =>
          Stream.eval(cb.actions).flatMap(a => postprocess(ctx, agent, request, response, template.copy(actions = a)))
        case ModelCall.Proceed(finalRequest) =>
          Stream.eval(IO.fromEither(agent.resolvedModel(ctx.tree).left.map(new IllegalStateException(_)))).flatMap {
            llm =>
              Stream.eval(Ref.of[IO, String](template.id)).flatMap { replyId =>
                val responses = llm
                  .generateContent(finalRequest, stream = ctx.runConfig.streamingMode == StreamingMode.Sse)
                  .handleErrorWith { error =>
                    Stream.eval(
                      Callbacks
                        .firstSome(
                          ctx.plugins.onModelError(cb, finalRequest, error) ::
                            agent.onModelErrorCallbacks.map(_(cb, finalRequest, error))
                        )
                        .flatMap(IO.fromOption(_)(error))
                    )
                  }
                  .evalMap { response =>
                    Callbacks
                      .firstSome(ctx.plugins.afterModel(cb, response) :: agent.afterModelCallbacks.map(_(cb, response)))
                      .map(_.getOrElse(response))
                  }
                ctx.telemetry
                  .callLlm(ctx, finalRequest, template.id)(responses)
                  .flatMap { response =>
                    Stream.eval((replyId.get, cb.actions).tupled).flatMap { case (id, actions) =>
                      val base = template.copy(id = id, actions = actions)
                      postprocess(ctx, agent, finalRequest, response, base).evalTap { e =>
                        IO.whenA(e.id == id && !e.isPartial)(ctx.newId.flatMap(replyId.set))
                      }
                    }
                  }
              }
          }
      }
    }

  /** Turns a response into events: the model's event, its function responses, and any transferred agent's run. */
  private def postprocess(
      ctx: InvocationContext,
      agent: LlmAgent,
      request: LlmRequest,
      response: LlmResponse,
      base: Event
  ): Stream[IO, Event] =
    if (
      response.content.isEmpty && response.errorCode.isEmpty && !response.interrupted.contains(true) &&
      !response.turnComplete.contains(true)
    ) Stream.empty
    else
      Stream.eval(buildModelResponseEvent(ctx, request, response, base)).flatMap { event =>
        if (event.functionCalls.isEmpty || event.isPartial) followTransfer(ctx, event)
        else
          Stream.emit(event) ++
            Stream
              .eval(Functions.handleFunctionCalls(ctx, agent, event, request.tools))
              .flatMap(response => Stream.emits(response.toList))
              .flatMap(followTransfer(ctx, _))
      }

  private def buildModelResponseEvent(
      ctx: InvocationContext,
      request: LlmRequest,
      response: LlmResponse,
      base: Event
  ): IO[Event] =
    ctx.now.flatMap { now =>
      val event = base.copy(
        timestamp = now,
        content = response.content,
        partial = response.partial,
        turnComplete = response.turnComplete,
        errorCode = response.errorCode,
        errorMessage = response.errorMessage,
        interrupted = response.interrupted,
        finishReason = response.finishReason,
        usageMetadata = response.usageMetadata,
        modelVersion = response.modelVersion,
        customMetadata = response.customMetadata
      )
      if (event.functionCalls.isEmpty || event.isPartial) IO.pure(event)
      else
        Functions.populateClientFunctionCallIds(event).map { withIds =>
          withIds.copy(longRunningToolIds = Functions.longRunningCallIds(withIds, request.tools))
        }
    }

  /**
   * Emits `event`, then, if it hands the conversation over, the target agent's run. The target starts only once the
   * caller has pulled (and so persisted) `event`, so it sees the transfer in its history.
   */
  private def followTransfer(ctx: InvocationContext, event: Event): Stream[IO, Event] =
    event.actions.transferToAgent match {
      case Some(target) if !event.isPartial =>
        ctx.tree.find(target) match {
          case Some(next) => Stream.emit(event) ++ next.runAsync(ctx)
          case None       =>
            Stream.emit(event) ++ Stream.raiseError[IO](new IllegalStateException(s"Agent not found: $target"))
        }
      case _ => Stream.emit(event)
    }
}
