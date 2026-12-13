/*
 * Copyright 2026 adk4s contributors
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

package adk4s.anthropic

import adk4s.models.{BaseLlm, LlmRequest, LlmResponse}
import adk4s.types.{Content => AdkContent, Part => AdkPart, Role => AdkRole, _}
import anthropic4s._
import cats.data.NonEmptyList
import cats.effect.{IO, Ref}
import fs2.Stream
import io.circe.{Json, JsonObject}

import java.util.Base64

/**
 * Claude, through anthropic4s. Upstream's counterpart is `com.google.adk.models.Claude`, over the official Java SDK.
 *
 * {{{
 * Anthropic4s.fromEnv[IO].use { client =>
 *   val claude = AnthropicLlm(client.messages, Model.ClaudeOpus5_5)
 *   val agent  = LlmAgent("assistant", model = Some(claude), instruction = "Be concise.")
 *   ...
 * }
 * }}}
 *
 * The non-streaming path uses `messages.create`, which anthropic4s refuses for a `maxTokens` that could outlast the
 * client timeout (about 21k); use `StreamingMode.Sse` for larger budgets. Entries of `config.extra` are sent as request
 * fields as they are (e.g. `"thinking" -> {"type": "adaptive"}`); `temperature`, `topP` and `topK` are not sent,
 * because the current API version rejects them.
 *
 * @param maxTokens
 *   used when the agent's config sets no `maxOutputTokens`
 */
final class AnthropicLlm(messages: Messages[IO], claude: Model, maxTokens: Int = 16000) extends BaseLlm {

  def model: String = claude.value

  def generateContent(request: LlmRequest, stream: Boolean): Stream[IO, LlmResponse] =
    Stream.eval(IO.fromEither(AnthropicLlm.toMessageRequest(request, claude, maxTokens))).flatMap { req =>
      if (!stream) Stream.eval(messages.create(req)).map(AnthropicLlm.fromMessage)
      else
        Stream.eval(Ref.of[IO, MessageAccumulator](MessageAccumulator.empty)).flatMap { acc =>
          val chunks = messages
            .stream(req)
            .evalTap(e => acc.get.flatMap(a => IO.fromEither(a.add(e))).flatMap(acc.set))
            .collect { case StreamEvent.ContentBlockDelta(_, Delta.Text(text)) =>
              LlmResponse(content = Some(AdkContent.model(text)), partial = Some(true))
            }
          chunks ++ Stream.eval(acc.get.flatMap(a => IO.fromEither(a.result))).map(AnthropicLlm.fromMessage)
        }
    }
}

object AnthropicLlm {

  def apply(messages: Messages[IO], model: Model, maxTokens: Int = 16000): AnthropicLlm =
    new AnthropicLlm(messages, model, maxTokens)

  private val EmptyObjectSchema = JsonObject("type" -> Json.fromString("object"), "properties" -> Json.obj())

  /** Translates an ADK request: contents to alternating messages, declarations to custom tools. */
  def toMessageRequest(request: LlmRequest, claude: Model, defaultMaxTokens: Int): Either[Throwable, MessageRequest] = {
    val model    = request.model.map(Model.of).getOrElse(claude)
    val turns    = mergeTurns(request.contents.flatMap(toParam))
    val withUser = turns match {
      case first :: _ if first.role == Role.Assistant => MessageParam.user("Continue.") :: turns
      case _                                          => turns
    }
    NonEmptyList
      .fromList(withUser)
      .toRight(new IllegalArgumentException("A Claude request needs at least one message."))
      .map { nel =>
        val config = request.config
        val base   = MessageRequest(model, config.maxOutputTokens.getOrElse(defaultMaxTokens), nel)
        val tools  = config.functionDeclarations.map { d =>
          ToolDefinition.custom(d.name, d.description, d.parameters.flatMap(_.asObject).getOrElse(EmptyObjectSchema))
        }
        val withSystem = config.systemInstruction.filter(_.nonEmpty).fold(base)(base.withSystem)
        val withTools  = if (tools.isEmpty) withSystem else withSystem.withTools(tools)
        val withStops  =
          if (config.stopSequences.isEmpty) withTools else withTools.withStopSequences(config.stopSequences)
        val withSchema = config.responseSchema.flatMap(_.asObject).fold(withStops) { schema =>
          withStops.withOutputConfig(OutputConfig.empty.withFormat(OutputFormat.jsonSchema(schema)))
        }
        config.extra.toList.foldLeft(withSchema) { case (r, (k, v)) => r.withExtra(k, v) }
      }
  }

  private def toParam(content: AdkContent): Option[MessageParam] = {
    val blocks = content.parts.flatMap(toBlock)
    if (blocks.isEmpty) None
    else if (content.role.contains(AdkRole.Model)) Some(MessageParam.assistant(blocks))
    else Some(MessageParam.user(blocks))
  }

  private def toBlock(part: AdkPart): List[ContentBlock] =
    if (part.isThought)
      part.thoughtSignature.toList.flatMap { sig =>
        Json
          .obj(
            "type"      -> Json.fromString("thinking"),
            "thinking"  -> Json.fromString(part.text.getOrElse("")),
            "signature" -> Json.fromString(sig)
          )
          .as[ContentBlock]
          .toOption
          .toList
      }
    else
      part.functionCall
        .map(c => ContentBlock.ToolUse(c.id.getOrElse(""), c.name, c.args))
        .orElse(part.functionResponse.map { r =>
          val onlyError = r.response.size == 1 && r.response("error").exists(_.isString)
          if (onlyError) ContentBlock.ToolResult.error(r.id.getOrElse(""), r.response("error").flatMap(_.asString).get)
          else ContentBlock.ToolResult(r.id.getOrElse(""), Json.fromJsonObject(r.response).noSpaces)
        })
        .orElse(part.text.filter(_.nonEmpty).map(ContentBlock.Text(_)))
        .orElse(part.inlineData.flatMap { blob =>
          val data = Base64.getEncoder.encodeToString(blob.bytes)
          if (blob.mimeType.startsWith("image/")) Some(ContentBlock.Image(Source.Base64(blob.mimeType, data)))
          else if (blob.mimeType == "application/pdf") Some(ContentBlock.Document(Source.pdf(data)))
          else None
        })
        .orElse(part.fileData.map(f => ContentBlock.Text(s"[file: ${f.fileUri}]")))
        .toList

  /** Claude wants alternating roles: consecutive same-role messages are merged, tool results first. */
  private def mergeTurns(params: List[MessageParam]): List[MessageParam] =
    params
      .foldLeft(List.empty[MessageParam]) {
        case (last :: rest, next) if last.role == next.role =>
          val blocks = last.content.blocks ++ next.content.blocks
          val sorted =
            if (next.role == Role.User) blocks.sortBy { case _: ContentBlock.ToolResult => 0; case _ => 1 } else blocks
          MessageParam(next.role, MessageContent.Blocks(sorted)) :: rest
        case (acc, next) => next :: acc
      }
      .reverse

  /** Translates a reply: text, thinking (with its signature, to be sent back) and tool calls. */
  def fromMessage(message: Message): LlmResponse = {
    val parts = message.content.collect {
      case ContentBlock.Text(text)  => AdkPart.text(text)
      case t: ContentBlock.Thinking => AdkPart.thought(t.thinking, t.signature)
      case t: ContentBlock.ToolUse  => AdkPart.functionCall(t.name, t.input, Some(t.id))
    }
    val refused = message.stopReason.contains(StopReason.Refusal)
    LlmResponse(
      content = if (parts.isEmpty) None else Some(AdkContent(Some(AdkRole.Model), parts)),
      finishReason = message.stopReason.map(_.value),
      errorCode = if (refused) Some("refusal") else None,
      errorMessage =
        if (refused) Some(message.stopDetails.flatMap(_.explanation).getOrElse("The model declined.")) else None,
      usageMetadata = Some(
        UsageMetadata(
          promptTokenCount = Some(message.usage.totalInputTokens.toInt),
          candidatesTokenCount = Some(message.usage.outputTokens.toInt),
          totalTokenCount = Some((message.usage.totalInputTokens + message.usage.outputTokens).toInt),
          cachedContentTokenCount = Some(message.usage.cacheReadInputTokens.toInt)
        )
      ),
      modelVersion = Some(message.model.value)
    )
  }
}
