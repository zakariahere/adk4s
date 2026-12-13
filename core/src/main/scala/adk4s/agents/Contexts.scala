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

package adk4s.agents

import adk4s.events.EventActions
import adk4s.sessions.State
import adk4s.types.{Content, Part}
import cats.effect.{IO, Ref}
import io.circe.syntax._
import io.circe.{Decoder, Encoder, Json}

/** A read-only view of the invocation, for instruction providers and toolsets. Ported from `ReadonlyContext`. */
class ReadonlyContext(val invocationContext: InvocationContext) {
  def invocationId: String         = invocationContext.invocationId
  def agentName: String            = invocationContext.agent.name
  def appName: String              = invocationContext.appName
  def userId: String               = invocationContext.userId
  def sessionId: String            = invocationContext.sessionId
  def branch: Option[String]       = invocationContext.branch
  def userContent: Option[Content] = invocationContext.userContent

  /** The session state as of now. */
  def currentState: IO[Map[String, Json]] = invocationContext.session.map(_.state)
}

/**
 * Session state as seen by a callback or a tool: reads see the writes made through this view, and the writes are
 * recorded as the state delta of the event the callback or tool produces. Ported from `State`'s delta-tracking
 * behaviour.
 */
final class StateView private[adk4s] (base: Map[String, Json], actions: Ref[IO, EventActions]) {

  def get(key: String): IO[Option[Json]] =
    actions.get.map { a =>
      a.stateDelta.get(key) match {
        case Some(v) => if (v.isNull) None else Some(v)
        case None    => base.get(key)
      }
    }

  /** The value of `key` decoded as `A`; fails if it does not decode. */
  def getAs[A: Decoder](key: String): IO[Option[A]] =
    get(key).flatMap {
      case None    => IO.pure(None)
      case Some(j) => IO.fromEither(j.as[A]).map(Some(_))
    }

  def contains(key: String): IO[Boolean] = get(key).map(_.isDefined)

  def set[A: Encoder](key: String, value: A): IO[Unit] =
    actions.update(a => a.copy(stateDelta = a.stateDelta.updated(key, value.asJson)))

  def update(delta: Map[String, Json]): IO[Unit] =
    actions.update(a => a.copy(stateDelta = a.stateDelta ++ delta))

  def remove(key: String): IO[Unit] = actions.update(a => a.copy(stateDelta = a.stateDelta.updated(key, State.Removed)))

  /** The whole state, with this view's writes applied. */
  def toMap: IO[Map[String, Json]] = actions.get.map(a => State.applyDelta(base, a.stateDelta))

  def hasDelta: IO[Boolean] = actions.get.map(_.stateDelta.nonEmpty)
}

/**
 * The context of an agent or model callback. Ported from `CallbackContext`: state writes and artifact saves made
 * through it become the actions of the event that follows the callback.
 */
class CallbackContext private[adk4s] (
    ictx: InvocationContext,
    private[adk4s] val actionsRef: Ref[IO, EventActions],
    baseState: Map[String, Json]
) extends ReadonlyContext(ictx) {

  val state: StateView = new StateView(baseState, actionsRef)

  def actions: IO[EventActions]                                = actionsRef.get
  def updateActions(f: EventActions => EventActions): IO[Unit] = actionsRef.update(f)

  def listArtifacts: IO[List[String]] =
    invocationContext.artifactService.fold(IO.pure(List.empty[String]))(
      _.listArtifactKeys(appName, userId, sessionId)
    )

  def loadArtifact(filename: String, version: Option[Int] = None): IO[Option[Part]] =
    invocationContext.artifactService.fold(IO.pure(Option.empty[Part]))(
      _.loadArtifact(appName, userId, sessionId, filename, version)
    )

  /** Saves a new version of an artifact and records it in the event's artifact delta. */
  def saveArtifact(filename: String, artifact: Part): IO[Int] =
    IO.fromOption(invocationContext.artifactService)(new IllegalStateException("Artifact service is not initialized."))
      .flatMap(_.saveArtifact(appName, userId, sessionId, filename, artifact))
      .flatTap(v => actionsRef.update(a => a.copy(artifactDelta = a.artifactDelta.updated(filename, v))))
}

object CallbackContext {
  def create(ctx: InvocationContext, actions: EventActions = EventActions.empty): IO[CallbackContext] =
    for {
      session <- ctx.session
      ref     <- Ref.of[IO, EventActions](actions)
    } yield new CallbackContext(ctx, ref, session.state)
}
