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

import adk4s.types.{FunctionDeclaration, Schema}
import cats.effect.IO
import io.circe.syntax._
import io.circe.{Decoder, Encoder, Json, JsonObject}

/**
 * A tool backed by a Scala function. Ported from `FunctionTool`, which builds the declaration from a Java method by
 * reflection. Here the arguments are a circe-decodable type and the schema is given explicitly (see
 * [[adk4s.types.Schema]]), which works the same on Scala 2.13 and 3.
 *
 * {{{
 * final case class CityArgs(city: String)
 * implicit val decoder: Decoder[CityArgs] = Decoder.forProduct1("city")(CityArgs.apply)
 *
 * val weather = FunctionTool[CityArgs, Json](
 *   "get_weather", "Returns the current weather in a city.",
 *   Schema.obj("city" -> Schema.string("The city"))("city")
 * )(args => IO.pure(Json.obj("forecast" -> Json.fromString("Sunny in " + args.city))))
 * }}}
 *
 * A result that encodes to a JSON object is the function response; any other value is wrapped as `{"result": value}`,
 * as upstream. Arguments that do not decode are reported to the model as an error result so that it can call again.
 */
final class FunctionTool private (
    val name: String,
    val description: String,
    parameters: Option[Json],
    response: Option[Json],
    override val isLongRunning: Boolean,
    run: (JsonObject, ToolContext) => IO[JsonObject]
) extends BaseTool {

  def declaration: Option[FunctionDeclaration] =
    Some(FunctionDeclaration(name, fullDescription, parameters, response))

  def runAsync(args: JsonObject, toolContext: ToolContext): IO[JsonObject] = run(args, toolContext)

  /** The same tool, marked long-running: an empty result means the real response comes later. */
  def asLongRunning: FunctionTool = new FunctionTool(name, description, parameters, response, true, run)

  /** Declares the JSON Schema of the result. */
  def withResponseSchema(schema: Json): FunctionTool =
    new FunctionTool(name, description, parameters, Some(schema), isLongRunning, run)

  private def fullDescription: String =
    if (!isLongRunning) description
    else {
      val note = "NOTE: This is a long-running operation. Do not call this tool again if it has already returned " +
        "some intermediate or pending status."
      if (description.isEmpty) note else s"$description\n\n$note"
    }
}

object FunctionTool {

  def apply[A: Decoder, B: Encoder](name: String, description: String, parameters: Json)(f: A => IO[B]): FunctionTool =
    withContext[A, B](name, description, parameters)((a, _) => f(a))

  def withContext[A: Decoder, B: Encoder](name: String, description: String, parameters: Json)(
      f: (A, ToolContext) => IO[B]
  ): FunctionTool =
    raw(name, description, parameters) { (args, ctx) =>
      Json.fromJsonObject(args).as[A] match {
        case Right(a)  => f(a, ctx).map(b => toResponse(b.asJson))
        case Left(err) =>
          IO.pure(
            JsonObject(
              "error" -> Json.fromString(
                s"Invoking `$name()` failed because its arguments are invalid: ${err.getMessage}. You could retry " +
                  "calling this tool, but it is IMPORTANT for you to provide all the mandatory parameters " +
                  "with the right types."
              )
            )
          )
      }
    }

  /** A tool over raw JSON arguments and results. */
  def raw(name: String, description: String, parameters: Json = Schema.empty)(
      f: (JsonObject, ToolContext) => IO[JsonObject]
  ): FunctionTool = new FunctionTool(name, description, Some(parameters), None, isLongRunning = false, f)

  /** The function response for a tool's return value: objects as they are, anything else under `result`. */
  def toResponse(value: Json): JsonObject =
    value.asObject.getOrElse(if (value.isNull) JsonObject.empty else JsonObject("result" -> value))
}
