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

package adk4s.models

import adk4s.tools.BaseTool
import adk4s.types._
import cats.effect.IO
import fs2.Stream
import io.circe.{Json, JsonObject}

import scala.util.matching.Regex

/**
 * What a flow sends to a model. Ported from `LlmRequest`. `tools` holds the tools behind the function declarations of
 * `config`, by name, so that the flow can run the calls the model makes.
 */
final case class LlmRequest(
    model: Option[String] = None,
    contents: List[Content] = Nil,
    config: GenerateContentConfig = GenerateContentConfig.empty,
    tools: Map[String, BaseTool] = Map.empty
) {

  /** Appends to the system instruction, separated by a blank line, as `LlmRequest.Builder.appendInstructions`. */
  def appendInstructions(instructions: List[String]): LlmRequest =
    if (instructions.isEmpty) this
    else {
      val joined = instructions.mkString("\n\n")
      val next   = config.systemInstruction.fold(joined)(existing => s"$existing\n\n$joined")
      copy(config = config.copy(systemInstruction = Some(next)))
    }

  def appendInstruction(instruction: String): LlmRequest = appendInstructions(List(instruction))

  /** Offers `tools` to the model: their declarations go into the config, and they are kept by name. */
  def appendTools(newTools: List[BaseTool]): LlmRequest = {
    val declared = newTools.flatMap(t => t.declaration.map(t -> _))
    copy(
      config = config.copy(functionDeclarations = config.functionDeclarations ++ declared.map(_._2)),
      tools = tools ++ declared.map { case (t, _) => t.name -> t }
    )
  }

  /** Asks for a JSON reply that matches `schema`. */
  def withOutputSchema(schema: Json): LlmRequest =
    copy(config = config.copy(responseSchema = Some(schema), responseMimeType = Some("application/json")))
}

/** One reply, or one chunk of a streamed reply, from a model. Ported from `LlmResponse`. */
final case class LlmResponse(
    content: Option[Content] = None,
    partial: Option[Boolean] = None,
    turnComplete: Option[Boolean] = None,
    errorCode: Option[String] = None,
    errorMessage: Option[String] = None,
    interrupted: Option[Boolean] = None,
    finishReason: Option[String] = None,
    usageMetadata: Option[UsageMetadata] = None,
    modelVersion: Option[String] = None,
    customMetadata: JsonObject = JsonObject.empty
)

object LlmResponse {
  def text(value: String): LlmResponse                  = LlmResponse(content = Some(Content.model(value)))
  def error(code: String, message: String): LlmResponse =
    LlmResponse(errorCode = Some(code), errorMessage = Some(message))
}

/**
 * A model. Ported from `BaseLlm`, with RxJava's `Flowable<LlmResponse>` replaced by an fs2 stream.
 *
 * With `stream = false` the stream holds one complete response. With `stream = true` it holds partial responses
 * (`partial = Some(true)`) as text arrives, then one complete, non-partial response that aggregates them: only that one
 * is persisted and has its function calls run.
 */
trait BaseLlm {

  /** The model id, e.g. `claude-opus-5-5`. */
  def model: String

  def generateContent(request: LlmRequest, stream: Boolean): Stream[IO, LlmResponse]
}

/**
 * Resolves model names to models. Ported from `LlmRegistry`, without its global mutable state: build one and give it to
 * the agents that name their model with a string.
 */
final case class LlmRegistry(factories: List[(Regex, String => BaseLlm)]) {

  def register(pattern: String)(factory: String => BaseLlm): LlmRegistry =
    copy(factories = factories :+ (pattern.r -> factory))

  def resolve(modelName: String): Either[String, BaseLlm] =
    factories
      .collectFirst { case (re, f) if re.pattern.matcher(modelName).matches() => f(modelName) }
      .toRight(s"No model registered for '$modelName'")
}

object LlmRegistry {
  val empty: LlmRegistry = LlmRegistry(Nil)
}
