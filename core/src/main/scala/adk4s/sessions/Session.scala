package adk4s.sessions

import adk4s.events.Event
import io.circe.Json

/**
 * A conversation between a user and an app: its events and its state. Immutable; the runner keeps the live copy
 * of the running invocation and replaces it as events are appended.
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
