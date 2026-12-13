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

package adk4s.types

import fs2.Chunk
import io.circe.{Json, JsonObject}

/**
 * The model-agnostic content model. Upstream uses `com.google.genai.types`; adk4s keeps the same shape (a [[Content]]
 * is a role and a list of [[Part]]s) so that model adapters translate at one seam.
 */
final case class Content(role: Option[String], parts: List[Part]) {

  /** All non-thought text parts, joined. */
  def text: String = parts.filterNot(_.isThought).flatMap(_.text).mkString

  def functionCalls: List[FunctionCall]         = parts.flatMap(_.functionCall)
  def functionResponses: List[FunctionResponse] = parts.flatMap(_.functionResponse)
}

object Content {
  def apply(role: String, parts: Part*): Content = Content(Some(role), parts.toList)
  def user(text: String): Content                = Content(Role.User, Part.text(text))
  def model(text: String): Content               = Content(Role.Model, Part.text(text))
  def fromParts(parts: Part*): Content           = Content(None, parts.toList)
}

object Role {
  val User  = "user"
  val Model = "model"
}

/** One piece of a [[Content]]. Exactly one of the payload fields is normally set. */
final case class Part(
    text: Option[String] = None,
    thought: Option[Boolean] = None,
    thoughtSignature: Option[String] = None,
    functionCall: Option[FunctionCall] = None,
    functionResponse: Option[FunctionResponse] = None,
    inlineData: Option[Blob] = None,
    fileData: Option[FileData] = None
) {
  def isThought: Boolean = thought.contains(true)

  /** Whether this part carries anything a model would see. A bare thought is invisible. */
  def isVisible: Boolean =
    !isThought && (text.exists(_.nonEmpty) || functionCall.isDefined || functionResponse.isDefined ||
      inlineData.isDefined || fileData.isDefined)
}

object Part {
  def text(value: String): Part                                      = Part(text = Some(value))
  def thought(value: String, signature: Option[String] = None): Part =
    Part(text = Some(value), thought = Some(true), thoughtSignature = signature)
  def functionCall(name: String, args: JsonObject, id: Option[String] = None): Part =
    Part(functionCall = Some(FunctionCall(id, name, args)))
  def functionResponse(name: String, response: JsonObject, id: Option[String] = None): Part =
    Part(functionResponse = Some(FunctionResponse(id, name, response)))
  def bytes(data: Array[Byte], mimeType: String): Part = Part(inlineData = Some(Blob(mimeType, Chunk.array(data))))
  def uri(fileUri: String, mimeType: Option[String] = None): Part = Part(fileData = Some(FileData(mimeType, fileUri)))
}

/** A call the model asks for. `id` is set by the model, or by adk4s (`adk-…`) when the model gives none. */
final case class FunctionCall(id: Option[String], name: String, args: JsonObject)

/** The answer to a [[FunctionCall]], matched by `id`. */
final case class FunctionResponse(id: Option[String], name: String, response: JsonObject)

final case class Blob(mimeType: String, data: Chunk[Byte]) {
  def bytes: Array[Byte] = data.toArray
}

final case class FileData(mimeType: Option[String], fileUri: String)

/**
 * A function the model may call. `parameters` and `response` are JSON Schema documents (see [[Schema]]); model adapters
 * translate them to the provider's dialect.
 */
final case class FunctionDeclaration(
    name: String,
    description: String,
    parameters: Option[Json] = None,
    response: Option[Json] = None
)

/** Token counts reported by a model. */
final case class UsageMetadata(
    promptTokenCount: Option[Int] = None,
    candidatesTokenCount: Option[Int] = None,
    totalTokenCount: Option[Int] = None,
    cachedContentTokenCount: Option[Int] = None,
    thoughtsTokenCount: Option[Int] = None
)

/**
 * Generation settings. Upstream reuses `GenerateContentConfig` from the GenAI SDK; this is the subset that is portable
 * across providers. Provider-specific settings go in `extra`, which an adapter may read.
 */
final case class GenerateContentConfig(
    systemInstruction: Option[String] = None,
    temperature: Option[Double] = None,
    topP: Option[Double] = None,
    topK: Option[Int] = None,
    maxOutputTokens: Option[Int] = None,
    stopSequences: List[String] = Nil,
    responseMimeType: Option[String] = None,
    responseSchema: Option[Json] = None,
    functionDeclarations: List[FunctionDeclaration] = Nil,
    extra: JsonObject = JsonObject.empty
)

object GenerateContentConfig {
  val empty: GenerateContentConfig = GenerateContentConfig()
}
