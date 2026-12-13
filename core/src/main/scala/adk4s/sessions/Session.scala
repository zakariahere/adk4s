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

package adk4s.sessions

import adk4s.events.Event
import io.circe.Json

/**
 * A conversation between a user and an app: its events and its state. Immutable; the runner keeps the live copy of the
 * running invocation and replaces it as events are appended.
 *
 * `state` is the merged view: session keys, plus `app:`-prefixed keys shared by every session of the app and
 * `user:`-prefixed keys shared by every session of the user.
 */
final case class Session(
    id: String,
    appName: String,
    userId: String,
    state: Map[String, Json] = Map.empty,
    events: Vector[Event] = Vector.empty,
    lastUpdateTime: Long = 0L
)

/** How much of a session's history [[BaseSessionService.getSession]] returns. */
final case class GetSessionConfig(numRecentEvents: Option[Int] = None, afterTimestamp: Option[Long] = None)

object GetSessionConfig {
  val all: GetSessionConfig = GetSessionConfig()
}

final case class SessionNotFound(appName: String, userId: String, sessionId: String)
    extends RuntimeException(s"Session not found: $appName/$userId/$sessionId")

/** State key prefixes and the delta arithmetic shared by every session service. Ported from `State`. */
object State {
  val AppPrefix  = "app:"
  val UserPrefix = "user:"
  val TempPrefix = "temp:"

  /** The value that removes a key when it appears in a state delta. */
  val Removed: Json = Json.Null

  /** Applies `delta` to `state`: a [[Removed]] value deletes the key. */
  def applyDelta(state: Map[String, Json], delta: Map[String, Json]): Map[String, Json] =
    delta.foldLeft(state) { case (acc, (k, v)) => if (v.isNull) acc - k else acc.updated(k, v) }

  /** Splits a delta into its app, user and session parts, with the prefixes removed from app and user keys. */
  def split(delta: Map[String, Json]): (Map[String, Json], Map[String, Json], Map[String, Json]) = {
    val app     = delta.collect { case (k, v) if k.startsWith(AppPrefix) => k.stripPrefix(AppPrefix) -> v }
    val user    = delta.collect { case (k, v) if k.startsWith(UserPrefix) => k.stripPrefix(UserPrefix) -> v }
    val session = delta.filter { case (k, _) => !k.startsWith(AppPrefix) && !k.startsWith(UserPrefix) }
    (app, user, session.filterNot { case (k, _) => k.startsWith(TempPrefix) })
  }

  def withoutTemp(delta: Map[String, Json]): Map[String, Json] = delta.filterNot(_._1.startsWith(TempPrefix))

  /** Renders a state value the way instruction templates show it: strings raw, anything else as JSON. */
  def render(value: Json): String = value.asString.getOrElse(if (value.isNull) "" else value.noSpaces)
}
