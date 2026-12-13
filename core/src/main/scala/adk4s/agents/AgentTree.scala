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

/**
 * The agents reachable from a root, indexed by name. Upstream stores a mutable parent pointer in every agent; here
 * agents are immutable values and the tree answers parent and lookup questions instead. Names must be unique in the
 * tree, which is what upstream's name-based lookups assume.
 */
final class AgentTree private (val root: BaseAgent, byName: Map[String, BaseAgent], parents: Map[String, BaseAgent]) {

  def find(name: String): Option[BaseAgent] = byName.get(name)

  def parentOf(agent: BaseAgent): Option[BaseAgent] = parents.get(agent.name)

  def contains(agent: BaseAgent): Boolean = byName.get(agent.name).exists(_ eq agent)

  /** `agent` and its ancestors, nearest first. */
  def lineage(agent: BaseAgent): List[BaseAgent] = agent :: parentOf(agent).fold(List.empty[BaseAgent])(lineage)

  def agents: Iterable[BaseAgent] = byName.values
}

object AgentTree {

  private val ValidName = "^[A-Za-z_][A-Za-z0-9_-]*$".r

  def apply(root: BaseAgent): Either[String, AgentTree] = {
    def walk(
        agent: BaseAgent,
        parent: Option[BaseAgent],
        acc: Either[String, (Map[String, BaseAgent], Map[String, BaseAgent])]
    ): Either[String, (Map[String, BaseAgent], Map[String, BaseAgent])] =
      acc.flatMap { case (names, parents) =>
        if (ValidName.findFirstIn(agent.name).isEmpty)
          Left(s"Invalid agent name '${agent.name}': it must be an identifier (letters, digits, '_' or '-').")
        else if (agent.name == "user") Left("Agent name cannot be 'user', which is reserved for end-user input.")
        else if (names.contains(agent.name)) Left(s"Agent name '${agent.name}' is used twice in the agent tree.")
        else {
          val next = (names.updated(agent.name, agent), parent.fold(parents)(p => parents.updated(agent.name, p)))
          agent.subAgents.foldLeft[Either[String, (Map[String, BaseAgent], Map[String, BaseAgent])]](Right(next)) {
            (a, child) => walk(child, Some(agent), a)
          }
        }
      }
    walk(root, None, Right((Map.empty, Map.empty))).map { case (names, parents) => new AgentTree(root, names, parents) }
  }

  def unsafe(root: BaseAgent): AgentTree = apply(root).fold(e => throw new IllegalArgumentException(e), identity)
}
