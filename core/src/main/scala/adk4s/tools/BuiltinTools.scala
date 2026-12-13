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

import adk4s.agents.{BaseAgent, LlmAgent, StreamingMode}
import adk4s.events.Event
import adk4s.memory.MemoryEntry
import adk4s.runner.Runner
import adk4s.sessions.InMemorySessionService
import adk4s.memory.InMemoryMemoryService
import adk4s.types.{Content, FunctionDeclaration, Role, Schema}
import cats.effect.{IO, Ref}
import io.circe.parser.parse
import io.circe.{Json, JsonObject}

/**
 * `transfer_to_agent`, which the flow offers to agents that have transfer targets. Ported from `AgentTransfer`.
 *
 * Unlike upstream, the target must be one the calling agent may transfer to (its sub-agents, and its parent and peers
 * unless disallowed). Any other name, which a confused or manipulated model could produce, comes back as an error
 * response and transfers nothing.
 */
object TransferToAgentTool {
  val Name = "transfer_to_agent"

  val tool: FunctionTool = FunctionTool.raw(
    Name,
    """Transfer the question to another agent.
      |
      |This tool hands off control to another agent when it's more suitable to answer the user's question
      |according to the agent's description.""".stripMargin,
    Schema.obj("agent_name" -> Schema.string("the agent name to transfer to."))("agent_name")
  ) { (args, ctx) =>
    val ictx    = ctx.invocationContext
    val allowed = ictx.agent match {
      case a: LlmAgent => a.transferTargets(ictx.tree).map(_.name)
      case _           => Nil
    }
    args("agent_name").flatMap(_.asString) match {
      case Some(agent) if allowed.contains(agent) => ctx.transferToAgent(agent).as(JsonObject.empty)
      case Some(agent)                            =>
        IO.pure(
          JsonObject(
            "error" -> Json.fromString(s"Cannot transfer to '$agent'. Available agents: ${allowed.mkString(", ")}.")
          )
        )
      case None => IO.pure(JsonObject("error" -> Json.fromString("agent_name is required.")))
    }
  }
}

/** `exit_loop`: lets an agent inside a [[adk4s.agents.LoopAgent]] end the loop. Ported from `ExitLoopTool`. */
object ExitLoopTool {
  val tool: FunctionTool = FunctionTool.raw(
    "exit_loop",
    "Exits the loop.\n\nCall this function only when you are instructed to do so."
  )((_, ctx) => (ctx.escalate *> ctx.skipSummarization).as(JsonObject.empty))
}

/** `load_memory`: searches the memory service for the current user. Ported from `LoadMemoryTool`. */
object LoadMemoryTool {
  val tool: FunctionTool = FunctionTool.raw(
    "load_memory",
    "Loads the memory for the current user.\n\nNOTE: Currently this tool only uses text part from the memory.",
    Schema.obj("query" -> Schema.string("The query to load the memory for."))("query")
  ) { (args, ctx) =>
    val query = args("query").flatMap(_.asString).getOrElse("")
    ctx.searchMemory(query).map { response =>
      JsonObject("memories" -> Json.arr(response.memories.map(LoadMemoryTool.render): _*))
    }
  }

  private def render(entry: MemoryEntry): Json =
    Json.obj(
      "author"    -> entry.author.fold(Json.Null)(Json.fromString),
      "timestamp" -> entry.timestamp.fold(Json.Null)(Json.fromLong),
      "text"      -> Json.fromString(entry.content.text)
    )
}

/**
 * Wraps an agent as a tool: the model calls it like a function and gets its final answer back, while the conversation
 * stays with the calling agent (unlike a transfer). Ported from `AgentTool`.
 *
 * The agent runs in a fresh in-memory session seeded with the caller's state; its state changes are copied back to the
 * caller. The argument is `request` (text), or the agent's `inputSchema` when it has one.
 *
 * @param skipSummarization
 *   end the caller's turn with the agent's answer instead of letting the caller's model summarize it
 */
final case class AgentTool(agent: BaseAgent, skipSummarization: Boolean = false) extends BaseTool {

  def name: String        = agent.name
  def description: String = agent.description

  private def inputSchema: Option[Json] = agent match {
    case a: LlmAgent => a.inputSchema
    case _           => None
  }

  private def outputSchema: Option[Json] = agent match {
    case a: LlmAgent => a.outputSchema
    case _           => None
  }

  def declaration: Option[FunctionDeclaration] =
    Some(
      FunctionDeclaration(
        name,
        description,
        Some(inputSchema.getOrElse(Schema.obj("request" -> Schema.string)("request")))
      )
    )

  def runAsync(args: JsonObject, toolContext: ToolContext): IO[JsonObject] = {
    val text =
      if (inputSchema.isDefined) Json.fromJsonObject(args).noSpaces
      else args("request").flatMap(_.asString).getOrElse(Json.fromJsonObject(args).noSpaces)
    val ictx = toolContext.invocationContext
    for {
      _        <- IO.whenA(skipSummarization)(toolContext.skipSummarization)
      sessions <- InMemorySessionService.create
      memory   <- InMemoryMemoryService.create
      runner = new Runner(
        appName = agent.name,
        agent = agent,
        sessionService = sessions,
        artifactService = ictx.artifactService,
        memoryService = Some(memory),
        plugins = ictx.plugins.plugins,
        telemetry = ictx.telemetry // so the agent's spans nest under this tool's
      )
      state   <- toolContext.state.toMap.map(_.filterNot(_._1.startsWith("_adk")))
      session <- sessions.createSession(agent.name, ictx.userId, state)
      last    <- Ref.of[IO, Option[Content]](None)
      // The nested run shares the caller's settings and LLM-call budget, so maxLlmCalls bounds the whole invocation.
      _ <- runner
        .runNested(
          ictx.userId,
          session.id,
          Content(Role.User, adk4s.types.Part.text(text)),
          ictx.runConfig.copy(streamingMode = StreamingMode.Off),
          ictx.llmCallsRef
        )
        .evalMap { (event: Event) =>
          IO.whenA(event.actions.stateDelta.nonEmpty)(toolContext.state.update(event.actions.stateDelta)) *>
            IO.whenA(event.content.isDefined)(last.set(event.content))
        }
        .compile
        .drain
      content <- last.get
    } yield {
      val merged = content.fold("")(_.parts.filterNot(_.isThought).flatMap(_.text).mkString("\n"))
      if (outputSchema.isDefined)
        parse(merged).toOption.flatMap(_.asObject).getOrElse(JsonObject("result" -> Json.fromString(merged)))
      else JsonObject("result" -> Json.fromString(merged))
    }
  }
}
