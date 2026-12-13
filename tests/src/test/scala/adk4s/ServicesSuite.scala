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

package adk4s

import adk4s.artifacts.InMemoryArtifactService
import adk4s.events.{Event, EventActions}
import adk4s.flows.Contents
import adk4s.memory.InMemoryMemoryService
import adk4s.sessions.{GetSessionConfig, InMemorySessionService}
import adk4s.types._
import io.circe.syntax._
import io.circe.{Json, JsonObject}
import munit.CatsEffectSuite

class ServicesSuite extends CatsEffectSuite {

  private def ev(id: String, author: String, content: Content, delta: Map[String, Json] = Map.empty, ts: Long = 0L) =
    Event(
      id = id,
      invocationId = "inv",
      author = author,
      content = Some(content),
      actions = EventActions(stateDelta = delta),
      timestamp = ts
    )

  test("app: and user: state are shared across sessions; session state is not") {
    for {
      svc <- InMemorySessionService.create
      s1  <- svc.createSession(
        "app",
        "u1",
        Map("app:theme" -> "dark".asJson, "user:lang" -> "fr".asJson, "own" -> 1.asJson)
      )
      s2  <- svc.createSession("app", "u1")
      s3  <- svc.createSession("app", "u2")
      _   <- svc.appendEvent(s2, ev("e1", "user", Content.user("x"), Map("user:lang" -> "en".asJson)))
      s1b <- svc.getSession("app", "u1", s1.id)
    } yield {
      assertEquals(s2.state.get("app:theme"), Some("dark".asJson))
      assertEquals(s2.state.get("own"), None)
      assertEquals(s3.state.get("user:lang"), None)
      assertEquals(s1b.flatMap(_.state.get("user:lang")), Some("en".asJson))
    }
  }

  test("a null in a state delta removes the key; getSession can trim history") {
    for {
      svc   <- InMemorySessionService.create
      s     <- svc.createSession("app", "u", Map("k" -> 1.asJson))
      s1    <- svc.appendEvent(s, ev("e1", "user", Content.user("a"), Map("k" -> Json.Null), ts = 10))
      _     <- svc.appendEvent(s1, ev("e2", "user", Content.user("b"), ts = 20))
      last  <- svc.getSession("app", "u", s.id, GetSessionConfig(numRecentEvents = Some(1)))
      after <- svc.getSession("app", "u", s.id, GetSessionConfig(afterTimestamp = Some(15)))
    } yield {
      assertEquals(s1.state.get("k"), None)
      assertEquals(last.map(_.events.map(_.id)), Some(Vector("e2")))
      assertEquals(after.map(_.events.map(_.id)), Some(Vector("e2")))
    }
  }

  test("artifacts are versioned; user: artifacts are shared across sessions") {
    for {
      svc    <- InMemoryArtifactService.create
      v0     <- svc.saveArtifact("app", "u", "s1", "report.txt", Part.text("v0"))
      v1     <- svc.saveArtifact("app", "u", "s1", "report.txt", Part.text("v1"))
      _      <- svc.saveArtifact("app", "u", "s1", "user:profile", Part.text("p"))
      latest <- svc.loadArtifact("app", "u", "s1", "report.txt")
      first  <- svc.loadArtifact("app", "u", "s1", "report.txt", Some(0))
      shared <- svc.loadArtifact("app", "u", "s2", "user:profile")
      keys   <- svc.listArtifactKeys("app", "u", "s1")
    } yield {
      assertEquals((v0, v1), (0, 1))
      assertEquals(latest.flatMap(_.text), Some("v1"))
      assertEquals(first.flatMap(_.text), Some("v0"))
      assertEquals(shared.flatMap(_.text), Some("p"))
      assertEquals(keys, List("report.txt", "user:profile"))
    }
  }

  test("memory search matches events sharing a word with the query") {
    for {
      sessions <- InMemorySessionService.create
      memory   <- InMemoryMemoryService.create
      s        <- sessions.createSession("app", "u")
      s1       <- sessions.appendEvent(s, ev("e1", "user", Content.user("My favourite colour is blue")))
      s2       <- sessions.appendEvent(s1, ev("e2", "a", Content.model("Noted!")))
      _        <- memory.addSessionToMemory(s2)
      found    <- memory.searchMemory("app", "u", "what colour?")
      none     <- memory.searchMemory("app", "other", "colour")
    } yield {
      assertEquals(found.memories.map(_.content.text), List("My favourite colour is blue"))
      assertEquals(none.memories, Nil)
    }
  }

  test("branch filtering respects dot-separated segments") {
    val e = ev("1", "a", Content.model("x")).copy(branch = Some("root.agent_1"))
    assert(Contents.belongsToBranch(Some("root.agent_1.child"), e))
    assert(!Contents.belongsToBranch(Some("root.agent_10"), e))
    assert(Contents.belongsToBranch(None, e))
  }

  test("a late function response is moved right after its call") {
    val call  = ev("1", "a", Content(Some(Role.Model), List(Part.functionCall("slow", JsonObject.empty, Some("c1")))))
    val other = ev("2", "user", Content.user("still there?"))
    val reply = ev("3", "a", Content.model("waiting"))
    val resp  = ev(
      "4",
      "user",
      Content(Some(Role.User), List(Part.functionResponse("slow", JsonObject("ok" -> Json.True), Some("c1"))))
    )
    val contents = Contents.getContents(None, List(call, other, reply, resp), "a")
    assertEquals(contents.size, 2)
    assertEquals(contents(1).functionResponses.flatMap(_.id), List("c1"))
  }
}
