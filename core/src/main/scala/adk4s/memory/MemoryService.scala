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

package adk4s.memory

import adk4s.sessions.Session
import adk4s.types.Content
import cats.effect.{IO, Ref}

/** A remembered piece of an earlier conversation. Ported from `MemoryEntry`. */
final case class MemoryEntry(content: Content, author: Option[String] = None, timestamp: Option[Long] = None)

final case class SearchMemoryResponse(memories: List[MemoryEntry])

/** Long-term memory across sessions. Ported from `BaseMemoryService`. */
trait BaseMemoryService {

  /** Adds a (usually finished) session to memory. Adding the same session again replaces it. */
  def addSessionToMemory(session: Session): IO[Unit]

  def searchMemory(appName: String, userId: String, query: String): IO[SearchMemoryResponse]
}

/**
 * Keyword memory in memory, for prototyping. Ported from `InMemoryMemoryService`: an event matches when it shares at
 * least one word with the query, case-insensitively.
 */
final class InMemoryMemoryService private (store: Ref[IO, Map[(String, String), Map[String, Session]]])
    extends BaseMemoryService {

  def addSessionToMemory(session: Session): IO[Unit] =
    store.update { m =>
      val key = (session.appName, session.userId)
      m.updated(key, m.getOrElse(key, Map.empty).updated(session.id, session))
    }

  def searchMemory(appName: String, userId: String, query: String): IO[SearchMemoryResponse] =
    store.get.map { m =>
      val queryWords = InMemoryMemoryService.words(query)
      val entries    = for {
        session <- m.getOrElse((appName, userId), Map.empty).values.toList.sortBy(_.lastUpdateTime)
        event   <- session.events.toList
        content <- event.content.toList
        if content.parts.exists(_.text.isDefined)
        if InMemoryMemoryService.words(content.text).exists(queryWords.contains)
      } yield MemoryEntry(content, Some(event.author), Some(event.timestamp))
      SearchMemoryResponse(entries)
    }
}

object InMemoryMemoryService {
  def create: IO[InMemoryMemoryService] =
    Ref.of[IO, Map[(String, String), Map[String, Session]]](Map.empty).map(new InMemoryMemoryService(_))

  private def words(text: String): Set[String] =
    "[A-Za-z0-9]+".r.findAllIn(text.toLowerCase).toSet
}
