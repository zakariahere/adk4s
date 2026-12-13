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

package adk4s.artifacts

import adk4s.types.Part
import cats.effect.{IO, Ref}

/**
 * Versioned binary or text artifacts attached to a session. Ported from `BaseArtifactService`. A file name that starts
 * with `user:` belongs to the user rather than to one session, and is visible from all of their sessions.
 */
trait BaseArtifactService {

  /** Saves a new version and returns its number, starting at 0. */
  def saveArtifact(appName: String, userId: String, sessionId: String, filename: String, artifact: Part): IO[Int]

  /** The given version, or the latest one. */
  def loadArtifact(
      appName: String,
      userId: String,
      sessionId: String,
      filename: String,
      version: Option[Int] = None
  ): IO[Option[Part]]

  def listArtifactKeys(appName: String, userId: String, sessionId: String): IO[List[String]]

  def deleteArtifact(appName: String, userId: String, sessionId: String, filename: String): IO[Unit]

  def listVersions(appName: String, userId: String, sessionId: String, filename: String): IO[List[Int]]
}

object BaseArtifactService {
  val UserPrefix = "user:"

  private[artifacts] def path(appName: String, userId: String, sessionId: String, filename: String): String =
    if (filename.startsWith(UserPrefix)) s"$appName/$userId/user/$filename"
    else s"$appName/$userId/$sessionId/$filename"
}

/** Artifacts in memory. Ported from `InMemoryArtifactService`. */
final class InMemoryArtifactService private (store: Ref[IO, Map[String, Vector[Part]]]) extends BaseArtifactService {
  import BaseArtifactService.path

  def saveArtifact(appName: String, userId: String, sessionId: String, filename: String, artifact: Part): IO[Int] =
    store.modify { m =>
      val key      = path(appName, userId, sessionId, filename)
      val versions = m.getOrElse(key, Vector.empty) :+ artifact
      (m.updated(key, versions), versions.size - 1)
    }

  def loadArtifact(
      appName: String,
      userId: String,
      sessionId: String,
      filename: String,
      version: Option[Int]
  ): IO[Option[Part]] =
    store.get.map { m =>
      m.get(path(appName, userId, sessionId, filename)).flatMap { versions =>
        version.fold(versions.lastOption)(v => versions.lift(v))
      }
    }

  def listArtifactKeys(appName: String, userId: String, sessionId: String): IO[List[String]] =
    store.get.map { m =>
      val sessionPrefix = s"$appName/$userId/$sessionId/"
      val userPrefix    = s"$appName/$userId/user/"
      m.keys.toList.collect {
        case k if k.startsWith(sessionPrefix) => k.stripPrefix(sessionPrefix)
        case k if k.startsWith(userPrefix)    => k.stripPrefix(userPrefix)
      }.sorted
    }

  def deleteArtifact(appName: String, userId: String, sessionId: String, filename: String): IO[Unit] =
    store.update(_ - path(appName, userId, sessionId, filename))

  def listVersions(appName: String, userId: String, sessionId: String, filename: String): IO[List[Int]] =
    store.get.map(_.get(path(appName, userId, sessionId, filename)).fold(List.empty[Int])(_.indices.toList))
}

object InMemoryArtifactService {
  def create: IO[InMemoryArtifactService] =
    Ref.of[IO, Map[String, Vector[Part]]](Map.empty).map(new InMemoryArtifactService(_))
}
