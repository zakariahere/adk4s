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

import adk4s.agents.{InvocationContext, LlmAgent, ReadonlyContext}
import adk4s.events.Event
import adk4s.models.LlmRequest
import adk4s.sessions.State
import adk4s.tools.{ToolContext, TransferToAgentTool}
import cats.effect.IO
import cats.syntax.all._

/** One step of building the request to a model. Ported from `RequestProcessor`. */
trait RequestProcessor {

  /** Returns the request to go on with, and events to emit before the model is called. */
  def process(ctx: InvocationContext, agent: LlmAgent, request: LlmRequest): IO[(LlmRequest, List[Event])]
}

object RequestProcessor {
  private[flows] def pure(request: LlmRequest): IO[(LlmRequest, List[Event])] = IO.pure((request, Nil))
}

/** Model, generation config and output schema. Ported from `Basic` (and the schema part of `OutputSchema`). */
object Basic extends RequestProcessor {
  def process(ctx: InvocationContext, agent: LlmAgent, request: LlmRequest): IO[(LlmRequest, List[Event])] =
    IO.fromEither(agent.resolvedModel(ctx.tree).left.map(new IllegalStateException(_))).flatMap { llm =>
      val config = agent.generateContentConfig.copy(
        functionDeclarations = request.config.functionDeclarations ++ agent.generateContentConfig.functionDeclarations
      )
      val withConfig = request.copy(model = Some(llm.model), config = config)
      RequestProcessor.pure(agent.outputSchema.fold(withConfig)(withConfig.withOutputSchema))
    }
}

/**
 * The global instruction of the root agent, then the agent's own, with `{state}` placeholders filled in. Ported from
 * `Instructions`.
 */
object Instructions extends RequestProcessor {
  def process(ctx: InvocationContext, agent: LlmAgent, request: LlmRequest): IO[(LlmRequest, List[Event])] = {
    val readonly = new ReadonlyContext(ctx)
    val global   = ctx.tree.root match {
      case root: LlmAgent if root.globalInstruction.nonEmpty =>
        InstructionTemplate.inject(root.globalInstruction, ctx).map(List(_))
      case _ => IO.pure(Nil)
    }
    val own = agent.instructionProvider match {
      case Some(provider)                     => provider(readonly).map(List(_))
      case None if agent.instruction.nonEmpty => InstructionTemplate.inject(agent.instruction, ctx).map(List(_))
      case None                               => IO.pure(Nil)
    }
    (global, own).mapN(_ ++ _).flatMap(is => RequestProcessor.pure(request.appendInstructions(is.filter(_.nonEmpty))))
  }
}

/** Who the agent is. Ported from `Identity`. */
object Identity extends RequestProcessor {
  def process(ctx: InvocationContext, agent: LlmAgent, request: LlmRequest): IO[(LlmRequest, List[Event])] = {
    val base = s"""You are an agent. Your internal name is "${agent.name}"."""
    val text =
      if (agent.description.nonEmpty) s"""$base The description about you is "${agent.description}".""" else base
    RequestProcessor.pure(request.appendInstruction(text))
  }
}

/** The agents this one may transfer to, and the `transfer_to_agent` tool. Ported from `AgentTransfer`. */
object AgentTransfer extends RequestProcessor {
  def process(ctx: InvocationContext, agent: LlmAgent, request: LlmRequest): IO[(LlmRequest, List[Event])] = {
    val targets = agent.transferTargets(ctx.tree)
    if (targets.isEmpty) RequestProcessor.pure(request)
    else
      ToolContext.create(ctx).flatMap { tc =>
        TransferToAgentTool.tool
          .processLlmRequest(request.appendInstruction(instructions(agent, targets, ctx)), tc)
          .map(r => (r, Nil))
      }
  }

  private def instructions(agent: LlmAgent, targets: List[adk4s.agents.BaseAgent], ctx: InvocationContext): String = {
    val infos  = targets.map(t => s"\nAgent name: ${t.name}\nAgent description: ${t.description}\n\n").mkString
    val names  = targets.map(t => s"`${t.name}`").sorted.mkString(", ")
    val parent = ctx.tree.parentOf(agent) match {
      case Some(p) if !agent.disallowTransferToParent =>
        s"\nIf neither you nor the other agents are best for the question, transfer to your parent agent ${p.name}.\n"
      case _ => ""
    }
    s"""
       |You have a list of other agents to transfer to:
       |
       |$infos
       |If you are the best to answer the question according to your description, you
       |can answer it.
       |
       |If another agent is better for answering the question according to its
       |description, call `transfer_to_agent` function to transfer the
       |question to that agent. When transferring, do not generate any text other than
       |the function call.
       |
       |**NOTE**: the only available agents for `transfer_to_agent` function are $names.
       |""".stripMargin + parent
  }
}

/** Adds the agent's tools and toolsets to the request. Ported from `BaseLlmFlow.getRequestProcessorFromTools`. */
object ToolsProcessor extends RequestProcessor {
  def process(ctx: InvocationContext, agent: LlmAgent, request: LlmRequest): IO[(LlmRequest, List[Event])] =
    ToolContext.create(ctx).flatMap { tc =>
      val readonly  = new ReadonlyContext(ctx)
      val withTools = agent.tools.foldLeftM(request)((r, t) => t.processLlmRequest(r, tc))
      withTools
        .flatMap { r =>
          agent.toolsets.foldLeftM(r) { (acc, set) =>
            set.processLlmRequest(acc, tc).flatMap { afterSet =>
              set.getTools(readonly).flatMap(_.foldLeftM(afterSet)((a, t) => t.processLlmRequest(a, tc)))
            }
          }
        }
        .map(r => (r, Nil))
    }
}

/** Fills `{key}`, `{key?}` and `{artifact.name}` placeholders. Ported from `InstructionUtils.injectSessionState`. */
object InstructionTemplate {
  private val Placeholder = "\\{+[^{}]*}+".r
  private val StateName   = "^[A-Za-z_][A-Za-z0-9_]*$".r
  private val Prefixes    = List(State.AppPrefix, State.UserPrefix, State.TempPrefix)

  def inject(template: String, ctx: InvocationContext): IO[String] =
    ctx.session.flatMap { session =>
      val matches = Placeholder.findAllMatchIn(template).toList
      matches
        .traverse(m => replacement(m.matched, session.state, ctx).map(r => (m.start, m.end, r)))
        .map { replacements =>
          val sb   = new StringBuilder
          val last = replacements.foldLeft(0) { case (pos, (start, end, r)) =>
            sb.append(template.substring(pos, start)).append(r); end
          }
          sb.append(template.substring(last)).toString
        }
    }

  private def replacement(raw: String, state: Map[String, io.circe.Json], ctx: InvocationContext): IO[String] = {
    val inner    = raw.dropWhile(_ == '{').reverse.dropWhile(_ == '}').reverse.trim
    val optional = inner.endsWith("?")
    val name     = inner.stripSuffix("?")
    if (name.startsWith("artifact.")) {
      val file = name.stripPrefix("artifact.")
      ctx.artifactService match {
        case None          => IO.raiseError(new IllegalStateException("Artifact service is not initialized."))
        case Some(service) =>
          service.loadArtifact(ctx.appName, ctx.userId, ctx.sessionId, file).flatMap {
            case Some(part)       => IO.pure(part.text.getOrElse(""))
            case None if optional => IO.pure("")
            case None             => IO.raiseError(new NoSuchElementException(s"Artifact $file not found."))
          }
      }
    } else if (!isValidStateName(name)) IO.pure(raw)
    else
      state.get(name) match {
        case Some(v)          => IO.pure(State.render(v))
        case None if optional => IO.pure("")
        case None             => IO.raiseError(new NoSuchElementException(s"Context variable not found: `$name`."))
      }
  }

  private def isValidStateName(name: String): Boolean = {
    val unprefixed = Prefixes.find(p => name.startsWith(p)).fold(name)(p => name.stripPrefix(p))
    StateName.findFirstIn(unprefixed).isDefined
  }
}
