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

package adk4s.openai

import adk4s.models.{BaseLlm, LlmRequest, LlmResponse}
import adk4s.types._
import cats.effect.{IO, Ref, Resource}
import fs2.Stream
import io.circe.parser.parse
import io.circe.syntax._
import io.circe.{Json, JsonObject}
import org.http4s._
import org.http4s.circe._
import org.http4s.client.Client
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.headers.{Accept, Authorization}

import java.util.Base64
import scala.concurrent.duration._

/**
 * Where and how to reach a Chat Completions endpoint.
 *
 * @param systemRole
 *   `"system"` for most servers; OpenAI's own models prefer `"developer"`
 * @param maxTokensParam
 *   `"max_tokens"` for most servers; OpenAI's reasoning models only accept `"max_completion_tokens"`
 * @param jsonSchemaOutput
 *   send an agent's output schema as `response_format: json_schema`. Turn off for servers that reject it; the schema is
 *   then described in the system instruction instead
 * @param streamUsage
 *   ask for token usage in the last streamed chunk (`stream_options.include_usage`)
 */
final case class OpenAiConfig(
    baseUrl: Uri,
    apiKey: Option[String] = None,
    systemRole: String = "system",
    maxTokensParam: String = "max_tokens",
    jsonSchemaOutput: Boolean = true,
    streamUsage: Boolean = true,
    headers: Map[String, String] = Map.empty,
    timeout: FiniteDuration = 10.minutes
) {
  def withApiKey(key: String): OpenAiConfig                 = copy(apiKey = Some(key))
  def withHeader(name: String, value: String): OpenAiConfig = copy(headers = headers.updated(name, value))
}

object OpenAiConfig {
  private def url(s: String): Uri = Uri.unsafeFromString(s.stripSuffix("/"))

  /** api.openai.com, with the parameter names its current models expect. */
  def openai(apiKey: String): OpenAiConfig =
    OpenAiConfig(
      url("https://api.openai.com/v1"),
      Some(apiKey),
      systemRole = "developer",
      maxTokensParam = "max_completion_tokens"
    )

  /** Any OpenAI-compatible server, e.g. `http://localhost:8000/v1` for vLLM. */
  def compatible(baseUrl: String, apiKey: Option[String] = None): OpenAiConfig = OpenAiConfig(url(baseUrl), apiKey)

  def ollama: OpenAiConfig                     = compatible("http://localhost:11434/v1")
  def lmStudio: OpenAiConfig                   = compatible("http://localhost:1234/v1")
  def llamaServer: OpenAiConfig                = compatible("http://localhost:8080/v1")
  def openRouter(apiKey: String): OpenAiConfig = compatible("https://openrouter.ai/api/v1", Some(apiKey))

  /**
   * `OPENAI_BASE_URL` (default: OpenAI) and `OPENAI_API_KEY` (optional for local servers). With the default URL the
   * OpenAI presets apply.
   */
  def fromEnv: IO[OpenAiConfig] = IO {
    val key = sys.env.get("OPENAI_API_KEY").filter(_.nonEmpty)
    sys.env.get("OPENAI_BASE_URL").filter(_.nonEmpty) match {
      case Some(base) => compatible(base, key)
      case None       => openai(key.getOrElse(""))
    }
  }
}

/** A non-2xx answer, or an error object in a stream. */
final case class OpenAiError(status: Int, body: String)
    extends RuntimeException(s"Chat Completions request failed with status $status: ${body.take(500)}")

/**
 * A model behind a Chat Completions endpoint: OpenAI, or any server that speaks its API (Ollama, LM Studio,
 * llama-server, vLLM, OpenRouter, ...).
 *
 * {{{
 * OpenAiLlm.resource(OpenAiConfig.ollama, "qwen3:8b").use { llm =>
 *   val agent = LlmAgent("assistant", model = Some(llm))
 *   ...
 * }
 * }}}
 *
 * Function responses become `tool` messages, function calls `tool_calls`, and an output schema becomes
 * `response_format: json_schema`. A `reasoning_content` field (DeepSeek, llama-server, Ollama, vLLM) becomes a thought
 * part, which is shown to the caller but never sent back. Entries of `config.extra` are sent as request fields as they
 * are (e.g. `"reasoning_effort" -> "low"`).
 *
 * @param maxTokens
 *   used when the agent's config sets no `maxOutputTokens`; when both are empty the server decides
 */
final class OpenAiLlm(client: Client[IO], config: OpenAiConfig, val model: String, maxTokens: Option[Int] = None)
    extends BaseLlm {

  def generateContent(request: LlmRequest, stream: Boolean): Stream[IO, LlmResponse] = {
    val body = OpenAiLlm.toRequestBody(request, model, config, maxTokens, stream)
    val http = Request[IO](Method.POST, config.baseUrl / "chat" / "completions")
      .withEntity(body)
      .putHeaders(
        config.apiKey.filter(_.nonEmpty).map(k => Authorization(Credentials.Token(AuthScheme.Bearer, k))).toList
      )
      .putHeaders(config.headers.toList.map { case (k, v) => Header.Raw(org.typelevel.ci.CIString(k), v) })
    if (!stream)
      Stream.eval(client.run(http).use { resp =>
        resp.bodyText.compile.string.flatMap { text =>
          if (!resp.status.isSuccess) IO.raiseError(OpenAiError(resp.status.code, text))
          else IO.fromEither(parse(text)).flatMap(json => IO.fromEither(OpenAiLlm.fromCompletion(json)))
        }
      })
    else
      Stream.resource(client.run(http.putHeaders(Accept(MediaType.`text/event-stream`)))).flatMap { resp =>
        if (!resp.status.isSuccess)
          Stream.eval(
            resp.bodyText.compile.string.flatMap(t => IO.raiseError[LlmResponse](OpenAiError(resp.status.code, t)))
          )
        else
          Stream.eval(Ref.of[IO, OpenAiLlm.StreamAccumulator](OpenAiLlm.StreamAccumulator.empty)).flatMap { acc =>
            val partials = OpenAiLlm
              .sseData(resp.body)
              .evalMap(chunk => IO.fromEither(OpenAiLlm.checkChunk(chunk)))
              .evalMap(chunk => acc.modify(a => (a.add(chunk), OpenAiLlm.partials(chunk))))
              .flatMap(rs => Stream.emits(rs))
            partials ++ Stream.eval(acc.get.map(_.result))
          }
      }
  }
}

object OpenAiLlm {

  /** A model whose HTTP client lives as long as the resource. */
  def resource(config: OpenAiConfig, model: String, maxTokens: Option[Int] = None): Resource[IO, OpenAiLlm] =
    EmberClientBuilder
      .default[IO]
      .withTimeout(config.timeout)
      .withIdleConnectionTime(config.timeout + 1.minute)
      .build
      .map(client => new OpenAiLlm(client, config, model, maxTokens))

  def apply(client: Client[IO], config: OpenAiConfig, model: String, maxTokens: Option[Int] = None): OpenAiLlm =
    new OpenAiLlm(client, config, model, maxTokens)

  private val EmptyObjectSchema = Json.obj("type" -> "object".asJson, "properties" -> Json.obj())

  // ---- request ----

  def toRequestBody(
      request: LlmRequest,
      model: String,
      config: OpenAiConfig,
      maxTokens: Option[Int],
      stream: Boolean
  ): Json = {
    val cfg        = request.config
    val schemaNote = cfg.responseSchema.filter(_ => !config.jsonSchemaOutput).map { s =>
      s"Reply only with a JSON value that matches this JSON Schema:\n${s.noSpaces}"
    }
    val system        = (cfg.systemInstruction.toList ++ schemaNote).filter(_.nonEmpty).mkString("\n\n")
    val systemMessage =
      if (system.isEmpty) Nil else List(Json.obj("role" -> config.systemRole.asJson, "content" -> system.asJson))
    val messages = systemMessage ++ request.contents.flatMap(toMessages)
    val tools    = cfg.functionDeclarations.map { d =>
      Json.obj(
        "type"     -> "function".asJson,
        "function" -> Json.obj(
          "name"        -> d.name.asJson,
          "description" -> d.description.asJson,
          "parameters"  -> d.parameters.getOrElse(EmptyObjectSchema)
        )
      )
    }
    val fields: List[Option[(String, Json)]] = List(
      Some("model"                                               -> request.model.getOrElse(model).asJson),
      Some("messages"                                            -> messages.asJson),
      Option.when(tools.nonEmpty)("tools"                        -> tools.asJson),
      Some("stream"                                              -> stream.asJson),
      Option.when(stream && config.streamUsage)("stream_options" -> Json.obj("include_usage" -> true.asJson)),
      cfg.maxOutputTokens.orElse(maxTokens).map(n => config.maxTokensParam -> n.asJson),
      cfg.temperature.map(t => "temperature" -> t.asJson),
      cfg.topP.map(p => "top_p" -> p.asJson),
      Option.when(cfg.stopSequences.nonEmpty)("stop" -> cfg.stopSequences.asJson),
      cfg.responseSchema.filter(_ => config.jsonSchemaOutput).map { s =>
        "response_format" -> Json.obj(
          "type"        -> "json_schema".asJson,
          "json_schema" -> Json.obj("name" -> "response".asJson, "schema" -> s)
        )
      }
    )
    Json.fromJsonObject(JsonObject.fromIterable(fields.flatten ++ cfg.extra.toList))
  }

  /** One ADK content becomes zero or more messages: tool results first, then the rest. */
  private def toMessages(content: Content): List[Json] = {
    val visible = content.parts.filterNot(_.isThought)
    if (content.role.contains(Role.Model)) {
      val text  = visible.flatMap(_.text).mkString
      val calls = visible.flatMap(_.functionCall).map { c =>
        Json.obj(
          "id"       -> c.id.getOrElse("").asJson,
          "type"     -> "function".asJson,
          "function" -> Json.obj("name" -> c.name.asJson, "arguments" -> Json.fromJsonObject(c.args).noSpaces.asJson)
        )
      }
      if (text.isEmpty && calls.isEmpty) Nil
      else
        List(
          Json.fromJsonObject(
            JsonObject.fromIterable(
              List("role" -> "assistant".asJson, "content" -> (if (text.isEmpty) Json.Null else text.asJson)) ++
                (if (calls.isEmpty) Nil else List("tool_calls" -> calls.asJson))
            )
          )
        )
    } else {
      val toolMessages = visible.flatMap(_.functionResponse).map { r =>
        Json.obj(
          "role"         -> "tool".asJson,
          "tool_call_id" -> r.id.getOrElse("").asJson,
          "content"      -> Json.fromJsonObject(r.response).noSpaces.asJson
        )
      }
      val pieces      = visible.filter(p => p.functionResponse.isEmpty).flatMap(userPiece)
      val userMessage = pieces match {
        case Nil                               => Nil
        case all if all.forall(_._1 == "text") =>
          List(Json.obj("role" -> "user".asJson, "content" -> all.map(_._2).mkString.asJson))
        case all =>
          List(
            Json.obj(
              "role"    -> "user".asJson,
              "content" -> all.map {
                case ("text", t)  => Json.obj("type" -> "text".asJson, "text" -> t.asJson)
                case (_, dataUrl) =>
                  Json.obj("type" -> "image_url".asJson, "image_url" -> Json.obj("url" -> dataUrl.asJson))
              }.asJson
            )
          )
      }
      toolMessages ++ userMessage
    }
  }

  /** ("text", text) or ("image", url) for a user part. */
  private def userPiece(part: Part): Option[(String, String)] =
    part.text
      .filter(_.nonEmpty)
      .map("text" -> _)
      .orElse(part.inlineData.filter(_.mimeType.startsWith("image/")).map { b =>
        "image" -> s"data:${b.mimeType};base64,${Base64.getEncoder.encodeToString(b.bytes)}"
      })
      .orElse(
        part.fileData.map(f =>
          if (f.mimeType.exists(_.startsWith("image/"))) "image" -> f.fileUri else "text" -> s"[file: ${f.fileUri}]"
        )
      )

  // ---- response ----

  private def toolCallPart(id: String, name: String, arguments: String): Part = {
    val args =
      if (arguments.trim.isEmpty) JsonObject.empty
      else parse(arguments).toOption.flatMap(_.asObject).getOrElse(JsonObject.empty)
    Part.functionCall(name, args, Option(id).filter(_.nonEmpty))
  }

  private def usage(json: Json): Option[UsageMetadata] =
    json.hcursor.downField("usage").focus.filterNot(_.isNull).map { u =>
      val c = u.hcursor
      UsageMetadata(
        promptTokenCount = c.get[Int]("prompt_tokens").toOption,
        candidatesTokenCount = c.get[Int]("completion_tokens").toOption,
        totalTokenCount = c.get[Int]("total_tokens").toOption,
        cachedContentTokenCount = c.downField("prompt_tokens_details").get[Int]("cached_tokens").toOption,
        thoughtsTokenCount = c.downField("completion_tokens_details").get[Int]("reasoning_tokens").toOption
      )
    }

  private def response(
      parts: List[Part],
      finish: Option[String],
      usageMeta: Option[UsageMetadata],
      modelVersion: Option[String]
  ) = {
    val filtered = finish.contains("content_filter")
    LlmResponse(
      content = if (parts.isEmpty) None else Some(Content(Some(Role.Model), parts)),
      finishReason = finish,
      errorCode = if (filtered) Some("content_filter") else None,
      errorMessage = if (filtered) Some("The reply was withheld by the content filter.") else None,
      usageMetadata = usageMeta,
      modelVersion = modelVersion
    )
  }

  def fromCompletion(json: Json): Either[Throwable, LlmResponse] = {
    val choice = json.hcursor.downField("choices").downN(0)
    val msg    = choice.downField("message")
    if (choice.focus.isEmpty) Left(OpenAiError(200, s"No choices in the reply: ${json.noSpaces.take(300)}"))
    else {
      val reasoning =
        msg.get[String]("reasoning_content").toOption.orElse(msg.get[String]("reasoning").toOption).filter(_.nonEmpty)
      val text  = msg.get[String]("content").toOption.filter(_.nonEmpty)
      val calls = msg.downField("tool_calls").values.toList.flatten.flatMap { c =>
        val h = c.hcursor
        h.downField("function").get[String]("name").toOption.map { name =>
          toolCallPart(
            h.get[String]("id").getOrElse(""),
            name,
            h.downField("function").get[String]("arguments").getOrElse("")
          )
        }
      }
      val parts = reasoning.map(Part.thought(_)).toList ++ text.map(Part.text).toList ++ calls
      Right(
        response(
          parts,
          choice.get[String]("finish_reason").toOption,
          usage(json),
          json.hcursor.get[String]("model").toOption
        )
      )
    }
  }

  // ---- streaming ----

  /**
   * The `data:` payloads of a server-sent event stream, up to `[DONE]`. The body is still read to its end: Ember holds
   * a connection whose response was left half-read until the server's keep-alive timeout, which would add seconds to
   * every model call.
   */
  def sseData(body: Stream[IO, Byte]): Stream[IO, Json] =
    body
      .through(fs2.text.utf8.decode)
      .through(fs2.text.lines)
      .map(_.trim)
      .filter(_.startsWith("data:"))
      .map(_.stripPrefix("data:").trim)
      .scan((false, "")) { case ((done, _), line) => (done || line == "[DONE]", line) }
      .collect { case (false, line) if line.nonEmpty => line }
      .evalMap(s => IO.fromEither(parse(s)))

  private[openai] def checkChunk(chunk: Json): Either[Throwable, Json] =
    chunk.hcursor.downField("error").focus match {
      case Some(err) if !err.isNull => Left(OpenAiError(500, err.noSpaces))
      case _                        => Right(chunk)
    }

  private def delta(chunk: Json) = chunk.hcursor.downField("choices").downN(0).downField("delta")

  /** The partial text responses a chunk carries. */
  private[openai] def partials(chunk: Json): List[LlmResponse] =
    delta(chunk).get[String]("content").toOption.filter(_.nonEmpty).toList.map { t =>
      LlmResponse(content = Some(Content.model(t)), partial = Some(true))
    }

  final private[openai] case class ToolCallSlot(id: String, name: String, arguments: String)

  /** The reply being assembled from streamed chunks. */
  final private[openai] case class StreamAccumulator(
      text: Vector[String],
      reasoning: Vector[String],
      calls: Map[Int, ToolCallSlot],
      finish: Option[String],
      usage: Option[UsageMetadata],
      model: Option[String]
  ) {
    def add(chunk: Json): StreamAccumulator = {
      val d          = delta(chunk)
      val toolDeltas = d.downField("tool_calls").values.toList.flatten.map(_.hcursor)
      val nextCalls  = toolDeltas.foldLeft(calls) { (acc, td) =>
        val index = td.get[Int]("index").getOrElse(acc.size)
        val slot  = acc.getOrElse(index, ToolCallSlot("", "", ""))
        val f     = td.downField("function")
        acc.updated(
          index,
          ToolCallSlot(
            td.get[String]("id").toOption.filter(_.nonEmpty).getOrElse(slot.id),
            slot.name + f.get[String]("name").getOrElse(""),
            slot.arguments + f.get[String]("arguments").getOrElse("")
          )
        )
      }
      val reasoningDelta = d.get[String]("reasoning_content").toOption.orElse(d.get[String]("reasoning").toOption)
      copy(
        text = text ++ d.get[String]("content").toOption.filter(_.nonEmpty),
        reasoning = reasoning ++ reasoningDelta.filter(_.nonEmpty),
        calls = nextCalls,
        finish = chunk.hcursor.downField("choices").downN(0).get[String]("finish_reason").toOption.orElse(finish),
        usage = OpenAiLlm.usage(chunk).orElse(usage),
        model = chunk.hcursor.get[String]("model").toOption.orElse(model)
      )
    }

    def result: LlmResponse = {
      val thought   = Option(reasoning.mkString).filter(_.nonEmpty).map(Part.thought(_)).toList
      val textPart  = Option(text.mkString).filter(_.nonEmpty).map(Part.text).toList
      val callParts = calls.toList.sortBy(_._1).map { case (_, s) => toolCallPart(s.id, s.name, s.arguments) }
      response(thought ++ textPart ++ callParts, finish, usage, model)
    }
  }

  private[openai] object StreamAccumulator {
    val empty: StreamAccumulator = StreamAccumulator(Vector.empty, Vector.empty, Map.empty, None, None, None)
  }
}
