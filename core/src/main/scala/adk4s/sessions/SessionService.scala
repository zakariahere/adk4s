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
import cats.effect.std.UUIDGen
import cats.effect.{Clock, IO, Ref}
import io.circe.Json

/** Stores sessions and their events. Ported from `BaseSessionService`. */
trait BaseSessionService {

  def createSession(
      appName: String,
      userId: String,
      state: Map[String, Json] = Map.empty,
      sessionId: Option[String] = None
  ): IO[Session]

  def getSession(
      appName: String,
      userId: String,
      sessionId: String,
      config: GetSessionConfig = GetSessionConfig.all
  ): IO[Option[Session]]

  /** The user's sessions of the app, without their events. */
  def listSessions(appName: String, userId: String): IO[List[Session]]

  def deleteSession(appName: String, userId: String, sessionId: String): IO[Unit]

  def listEvents(appName: String, userId: String, sessionId: String): IO[Vector[Event]] =
    getSession(appName, userId, sessionId).map(_.fold(Vector.empty[Event])(_.events))

  /**
   * Persists `event` and returns the session as stored afterwards. A partial event is not persisted. `temp:` keys are
   * removed from the stored event's state delta; the runner keeps them for the running invocation.
   */
  def appendEvent(session: Session, event: Event): IO[Session]
}

/**
 * Sessions in memory, for tests and local development. Ported from `InMemorySessionService`: app and user state are
 * kept apart from session state and merged into every session returned.
 */
final class InMemorySessionService private (store: Ref[IO, InMemorySessionService.Store]) extends BaseSessionService {

  def createSession(
      appName: String,
      userId: String,
      state: Map[String, Json],
      sessionId: Option[String]
  ): IO[Session] =
    for {
      id  <- sessionId.map(_.trim).filter(_.nonEmpty).fold(UUIDGen[IO].randomUUID.map(_.toString))(IO.pure)
      now <- Clock[IO].realTime.map(_.toMillis)
      (app, user, own) = State.split(state)
      created <- store.modify { s =>
        if (s.sessions.contains((appName, userId, id))) (s, None)
        else {
          val session = Session(id, appName, userId, own, Vector.empty, now)
          val next    = s.copy(
            sessions = s.sessions.updated((appName, userId, id), session),
            appState = s.appState.updated(appName, State.applyDelta(s.appState.getOrElse(appName, Map.empty), app)),
            userState = s.userState.updated(
              (appName, userId),
              State.applyDelta(s.userState.getOrElse((appName, userId), Map.empty), user)
            )
          )
          (next, Some(next.merged(session)))
        }
      }
      session <- IO.fromOption(created)(new IllegalArgumentException(s"Session $id already exists"))
    } yield session

  def getSession(appName: String, userId: String, sessionId: String, config: GetSessionConfig): IO[Option[Session]] =
    store.get.map { s =>
      s.sessions.get((appName, userId, sessionId)).map { session =>
        val afterTs = config.afterTimestamp.fold(session.events)(ts => session.events.filter(_.timestamp >= ts))
        val trimmed = config.numRecentEvents.fold(afterTs)(n => afterTs.takeRight(n))
        s.merged(session.copy(events = trimmed))
      }
    }

  def listSessions(appName: String, userId: String): IO[List[Session]] =
    store.get.map { s =>
      s.sessions.collect {
        case ((a, u, _), session) if a == appName && u == userId => s.merged(session.copy(events = Vector.empty))
      }.toList
    }

  def deleteSession(appName: String, userId: String, sessionId: String): IO[Unit] =
    store.update(s => s.copy(sessions = s.sessions - ((appName, userId, sessionId))))

  def appendEvent(session: Session, event: Event): IO[Session] =
    if (event.isPartial) IO.pure(session)
    else {
      val stored = event.copy(actions = event.actions.copy(stateDelta = State.withoutTemp(event.actions.stateDelta)))
      val key    = (session.appName, session.userId, session.id)
      store.modify { s =>
        s.sessions.get(key) match {
          case None          => (s, Left(SessionNotFound(session.appName, session.userId, session.id)))
          case Some(current) =>
            val (app, user, own) = State.split(stored.actions.stateDelta)
            val updated          = current.copy(
              state = State.applyDelta(current.state, own),
              events = current.events :+ stored,
              lastUpdateTime = math.max(current.lastUpdateTime, stored.timestamp)
            )
            val userKey = (session.appName, session.userId)
            val next    = s.copy(
              sessions = s.sessions.updated(key, updated),
              appState = s.appState.updated(
                session.appName,
                State.applyDelta(s.appState.getOrElse(session.appName, Map.empty), app)
              ),
              userState =
                s.userState.updated(userKey, State.applyDelta(s.userState.getOrElse(userKey, Map.empty), user))
            )
            (next, Right(next.merged(updated)))
        }
      }.rethrow
    }
}

object InMemorySessionService {

  final private[sessions] case class Store(
      sessions: Map[(String, String, String), Session],
      appState: Map[String, Map[String, Json]],
      userState: Map[(String, String), Map[String, Json]]
  ) {
    def merged(session: Session): Session = {
      val app  = appState.getOrElse(session.appName, Map.empty).map { case (k, v) => (State.AppPrefix + k) -> v }
      val user = userState.getOrElse((session.appName, session.userId), Map.empty).map { case (k, v) =>
        (State.UserPrefix + k) -> v
      }
      session.copy(state = session.state ++ app ++ user)
    }
  }

  def create: IO[InMemorySessionService] =
    Ref.of[IO, Store](Store(Map.empty, Map.empty, Map.empty)).map(new InMemorySessionService(_))

}
