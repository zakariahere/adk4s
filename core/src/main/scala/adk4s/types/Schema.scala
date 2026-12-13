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

import io.circe.Json

/**
 * A small builder for the JSON Schema documents that describe tool parameters and structured outputs.
 *
 * {{{
 * Schema.obj(
 *   "city"  -> Schema.string("The city to look up"),
 *   "units" -> Schema.enumOf("celsius", "fahrenheit")
 * )(required = "city")
 * }}}
 */
object Schema {
  def string: Json                       = Json.obj("type" -> Json.fromString("string"))
  def string(description: String): Json  = withDescription(string, description)
  def integer: Json                      = Json.obj("type" -> Json.fromString("integer"))
  def integer(description: String): Json = withDescription(integer, description)
  def number: Json                       = Json.obj("type" -> Json.fromString("number"))
  def number(description: String): Json  = withDescription(number, description)
  def boolean: Json                      = Json.obj("type" -> Json.fromString("boolean"))
  def boolean(description: String): Json = withDescription(boolean, description)

  def array(items: Json): Json                      = Json.obj("type" -> Json.fromString("array"), "items" -> items)
  def array(items: Json, description: String): Json = withDescription(array(items), description)

  def enumOf(values: String*): Json =
    Json.obj("type" -> Json.fromString("string"), "enum" -> Json.arr(values.map(Json.fromString): _*))

  /** An object schema. Call the result with the names of the required properties, or with none. */
  def obj(properties: (String, Json)*): Required = new Required(properties.toList)

  /** An object with no properties: a tool that takes no arguments. */
  val empty: Json = Json.obj("type" -> Json.fromString("object"), "properties" -> Json.obj())

  def withDescription(schema: Json, description: String): Json =
    schema.mapObject(_.add("description", Json.fromString(description)))

  final class Required private[Schema] (properties: List[(String, Json)]) {
    def apply(required: String*): Json = {
      val base = Json.obj("type" -> Json.fromString("object"), "properties" -> Json.obj(properties: _*))
      if (required.isEmpty) base
      else base.mapObject(_.add("required", Json.arr(required.map(Json.fromString): _*)))
    }

    /** Every property is required. */
    def allRequired: Json = apply(properties.map(_._1): _*)
  }
}
