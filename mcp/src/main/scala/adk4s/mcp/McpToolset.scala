/*
 * Copyright 2026 adk4s contributors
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

package adk4s.mcp

import adk4s.agents.ReadonlyContext
import adk4s.tools.{BaseTool, BaseToolset, ToolContext}
import adk4s.types.FunctionDeclaration
import cats.effect.{IO, Resource}
import io.circe.parser.parse
import io.circe.syntax._
import io.circe.{Encoder, Json, JsonObject}
import org.http4s.{Headers, Uri}
import whiskers.client.McpClient
import whiskers.http4s.WhiskersEmber
import whiskers.stdio.StdioClient
import whiskers.{CallToolResult, Content, Implementation, Tool}

/**
 * Turns the result of an MCP tool call into the function response the model sees. Ported from `CallToolResultMapper`.
 */
trait CallToolResultMapper {
  def apply(tool: Tool, result: CallToolResult): JsonObject
}

object CallToolResultMapper {

  /**
   * Upstream's default: the text content only, under `text_output`, each text parsed as a JSON object when it is one
   * and kept under `text` otherwise. A failed call becomes `{"error": "Tool execution failed. Details: ..."}`.
   */
  val textOutput: CallToolResultMapper = new CallToolResultMapper {
    def apply(tool: Tool, result: CallToolResult): JsonObject = {
      val texts = result.content.collect { case Content.Text(t, _) => t }
      if (result.isError) {
        val details = texts.headOption.filter(_.nonEmpty).fold("")(t => s" Details: $t")
        JsonObject("error" -> s"Tool execution failed.$details".asJson)
      } else if (result.content.isEmpty) JsonObject.empty
      else if (texts.isEmpty)
        JsonObject(
          "error"           -> s"Tool '${tool.name}' returned content that is not text.".asJson,
          "content_details" -> result.content.map(c => c.getClass.getSimpleName).asJson
        )
      else
        JsonObject("text_output" -> texts.map { t =>
          parse(t).toOption.flatMap(_.asObject).fold(Json.obj("text" -> t.asJson))(Json.fromJsonObject)
        }.asJson)
    }
  }

  /**
   * `structuredContent` when the server sends it (MCP's typed results), else [[textOutput]]. A structured value that is
   * not an object is wrapped as `{"result": ...}`.
   */
  val structured: CallToolResultMapper = new CallToolResultMapper {
    def apply(tool: Tool, result: CallToolResult): JsonObject =
      result.structuredContent match {
        case Some(json) if !result.isError => json.asObject.getOrElse(JsonObject("result" -> json))
        case _                             => textOutput(tool, result)
      }
  }

  /** The whole result in MCP's wire format: `content`, plus `structuredContent` and `isError` when set. */
  val fullResult: CallToolResultMapper = new CallToolResultMapper {
    def apply(tool: Tool, result: CallToolResult): JsonObject =
      Encoder[CallToolResult].apply(result).asObject.getOrElse(JsonObject.empty)
  }
}

/**
 * One tool of an MCP server, as an ADK tool. Ported from `McpTool`.
 *
 * The model sees the server's name (with the toolset's prefix, if any), description and input schema. Calls go to the
 * server through `client`. A tool failure the server reports (`isError`) reaches the model through `mapper`; a protocol
 * error (`McpException`) fails the call, so `onToolError` callbacks can handle it.
 */
final class McpTool(val client: McpClient[IO], val mcpTool: Tool, mapper: CallToolResultMapper, prefix: Option[String])
    extends BaseTool {

  val name: String        = prefix.fold(mcpTool.name)(p => s"${p}_${mcpTool.name}")
  val description: String = mcpTool.description.orElse(mcpTool.title).getOrElse("")

  def declaration: Option[FunctionDeclaration] =
    Some(FunctionDeclaration(name, description, Some(Json.fromJsonObject(mcpTool.inputSchema))))

  def runAsync(args: JsonObject, toolContext: ToolContext): IO[JsonObject] =
    client.callTool(mcpTool.name, args).map(mapper(mcpTool, _))
}

/**
 * The tools of an MCP server, as an ADK toolset. Ported from `McpToolset`, on whiskers (MCP 2026-07-28; its client also
 * speaks to 2025 servers).
 *
 * The tool list is read from the server for each model call (whiskers caches it as long as the server allows), so tools
 * the server adds or removes show up on the next turn. Open one client and share it:
 *
 * {{{
 * McpToolset.stdio("npx", List("-y", "@modelcontextprotocol/server-filesystem", "/tmp")).use { files =>
 *   val agent = LlmAgent("assistant", model = Some(llm), toolsets = List(files.withToolFilter("read_file")))
 *   ...
 * }
 * }}}
 */
final class McpToolset private (
    val client: McpClient[IO],
    filter: (Tool, ReadonlyContext) => Boolean,
    mapper: CallToolResultMapper,
    prefix: Option[String]
) extends BaseToolset {

  def getTools(ctx: ReadonlyContext): IO[List[BaseTool]] =
    client.listTools.map(_.filter(filter(_, ctx)).map(t => new McpTool(client, t, mapper, prefix)))

  /** Only the tools with these names. */
  def withToolFilter(names: String*): McpToolset = {
    val keep = names.toSet
    withToolPredicate((t, _) => keep.contains(t.name))
  }

  /**
   * Only the tools `predicate` accepts, e.g. by their annotations:
   * `(t, _) => t.annotations.exists(_.readOnlyHint.contains(true))`.
   */
  def withToolPredicate(predicate: (Tool, ReadonlyContext) => Boolean): McpToolset =
    new McpToolset(client, predicate, mapper, prefix)

  /** How results become function responses. [[CallToolResultMapper.textOutput]] by default, as upstream. */
  def withResultMapper(m: CallToolResultMapper): McpToolset = new McpToolset(client, filter, m, prefix)

  /** Names the tools `<prefix>_<name>`, to keep two servers' tools apart. */
  def withToolNamePrefix(p: String): McpToolset = new McpToolset(client, filter, mapper, Some(p))
}

object McpToolset {

  /** How adk4s introduces itself to MCP servers. */
  val ClientInfo: Implementation = Implementation("adk4s", "0.1.0")

  /** The tools of the server behind `client`. */
  def apply(client: McpClient[IO]): McpToolset =
    new McpToolset(client, (_, _) => true, CallToolResultMapper.textOutput, None)

  /**
   * Launches `command args...` and speaks MCP over its stdin and stdout. Releasing the resource stops the server.
   */
  def stdio(command: String, args: List[String] = Nil, info: Implementation = ClientInfo): Resource[IO, McpToolset] =
    StdioClient.process[IO](command, args).evalMap(transport => McpClient(transport, info)).map(apply)

  /** The MCP server at `endpoint` (Streamable HTTP), e.g. `uri"http://127.0.0.1:8080/mcp"`. */
  def http(
      endpoint: Uri,
      headers: Headers = Headers.empty,
      info: Implementation = ClientInfo
  ): Resource[IO, McpToolset] =
    WhiskersEmber.client[IO](endpoint, info, headers).map(apply)
}
