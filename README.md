# adk4s

[![CI](https://github.com/zakariahere/adk4s/actions/workflows/ci.yml/badge.svg)](https://github.com/zakariahere/adk4s/actions/workflows/ci.yml)

A Scala port of Google's [Agent Development Kit for Java](https://github.com/google/adk-java), on Cats Effect 3 and
fs2. Agents, tools, callbacks, sessions and the runner keep ADK's semantics; RxJava becomes `IO` and
`fs2.Stream`.

> **Unofficial.** This is a community project. It is not affiliated with or endorsed by Google.

| Module | Scala | What |
|---|---|---|
| `adk4s-core` | 2.13, 3 | agents, LLM flow, tools, sessions, artifacts, memory, runner, plugins |
| `adk4s-testkit` | 2.13, 3 | `ScriptedLlm`: a scripted model for tests, no network |
| `adk4s-anthropic` | 2.13 | Claude through [anthropic4s](https://anthropic4s.zakaria.lu) |
| `adk4s-openai` | 2.13, 3 | OpenAI and OpenAI-compatible servers (Ollama, LM Studio, llama-server, vLLM, OpenRouter) over Chat Completions |
| `adk4s-mcp` | 2.13, 3 | the tools of MCP servers as a toolset, over stdio or Streamable HTTP, through [whiskers](https://github.com/zakariahere/whiskers) |

Tracing is built into core: OpenTelemetry spans and metrics through otel4s, no-ops until you turn them on.

## Install

adk4s is not on Maven Central yet. Build it from source, then depend on the snapshot:

```
git clone https://github.com/zakariahere/adk4s && cd adk4s && sbt +publishLocal
```

```scala
libraryDependencies ++= Seq(
  "io.github.zakariahere" %% "adk4s-core"    % "0.1.0-SNAPSHOT",
  "io.github.zakariahere" %% "adk4s-openai"  % "0.1.0-SNAPSHOT", // and/or adk4s-anthropic (2.13), adk4s-mcp
  "io.github.zakariahere" %% "adk4s-testkit" % "0.1.0-SNAPSHOT" % Test
)
```

[adk4s-plugin](https://github.com/zakariahere/adk4s-plugin) teaches Claude Code this API, with compiled examples.

## An agent with a tool

```scala
import adk4s.agents.LlmAgent
import adk4s.anthropic.AnthropicLlm
import adk4s.runner.InMemoryRunner
import adk4s.tools.FunctionTool
import adk4s.types.{Content, Schema}
import anthropic4s.{Anthropic4s, Model}
import cats.effect.IO
import io.circe.{Decoder, Json}

final case class CityArgs(city: String)
implicit val decoder: Decoder[CityArgs] = Decoder.forProduct1("city")(CityArgs.apply)

val weather = FunctionTool[CityArgs, Json](
  "get_weather", "Returns the current weather in a city.",
  Schema.obj("city" -> Schema.string("The city"))("city")
)(args => IO.pure(Json.obj("forecast" -> Json.fromString(s"Sunny in ${args.city}"))))

val program: IO[Unit] = Anthropic4s.fromEnv[IO].use { client =>
  val agent = LlmAgent(
    "weather",
    model = Some(AnthropicLlm(client.messages, Model.ClaudeSonnet5_5)),
    instruction = "Answer weather questions with get_weather.",
    tools = List(weather)
  )
  for {
    runner  <- InMemoryRunner(agent)
    session <- runner.sessionService.createSession(runner.appName, "user-1")
    _ <- runner.runAsync("user-1", session.id, Content.user("Weather in Lisbon?"))
      .evalMap(e => IO.println(s"${e.author}: ${e.text}"))
      .compile.drain
  } yield ()
}
```

## Other models

Any `BaseLlm` works. For OpenAI or a compatible server:

```scala
OpenAiLlm.resource(OpenAiConfig.ollama, "qwen3:8b").use { llm =>      // or OpenAiConfig.openai(key),
  val agent = LlmAgent("assistant", model = Some(llm), tools = ...)   // .lmStudio, .llamaServer,
  ...                                                                 // .openRouter(key), .compatible(url)
}
```

`OpenAiConfig` also says how the server wants to be spoken to: `systemRole` (`developer` for OpenAI),
`maxTokensParam` (`max_completion_tokens` for OpenAI), and `jsonSchemaOutput = false` for servers that reject
`response_format: json_schema` (the schema then goes into the system message).

## MCP tools

```scala
McpToolset.stdio("npx", List("-y", "@modelcontextprotocol/server-filesystem", "/tmp")).use { files =>
  val agent = LlmAgent("assistant", model = Some(llm), toolsets = List(files))
  ...
}
```

`McpToolset.http(uri"http://127.0.0.1:8080/mcp")` for a Streamable HTTP server, or `McpToolset(client)` for a
whiskers `McpClient` you built yourself (OAuth, an `InputHandler`, an in-memory server in tests). Narrow what the
model sees with `withToolFilter("read_file")`, `withToolPredicate((tool, ctx) => ...)` (e.g. on
`readOnlyHint`) and `withToolNamePrefix("fs")`. Results reach the model as upstream shapes them (`text_output`,
or `error` when the server reports a failure); `withResultMapper(CallToolResultMapper.structured)` keeps MCP's
`structuredContent` instead.

## Tracing

```scala
OtelJava.autoConfigured[IO]().use { otel =>
  for {
    telemetry <- Telemetry.create(otel.tracerProvider, otel.meterProvider)
    runner    <- InMemoryRunner(agent, telemetry = telemetry)   // or new Runner(..., telemetry = telemetry)
    ...
  } yield ()
}
```

Every run is one trace: `invocation` > `invoke_agent <agent>` > `call_llm` and `execute_tool <tool>`, with
transferred agents, parallel branches and agents called as tools nested where they ran. Names and attributes are
ADK's (GenAI conventions plus `gcp.vertex.agent.*`): model, token usage, finish reason, tool call ids, errors.
Prompts, replies and tool payloads are recorded only with `ADK_CAPTURE_MESSAGE_CONTENT_IN_SPANS=true`.

## Multi-agent

- **Transfer**: give an `LlmAgent` `subAgents`; the model gets `transfer_to_agent` and the list of agents it can
  hand over to. The next message goes back to whoever answered last.
- **Agent as a tool**: `AgentTool(agent)`. The caller keeps the conversation and gets the agent's answer.
- **Workflows**: `SequentialAgent`, `ParallelAgent` (each child in its own branch) and `LoopAgent` (stops on
  `exit_loop` or `maxIterations`).
- **State between agents**: `outputKey = Some("draft")` on one, `instruction = "Review: {draft}"` on the next.

## Testing

```scala
for {
  llm    <- ScriptedLlm.of(Replies.call("get_weather", JsonObject("city" -> "Paris".asJson)), Replies.text("Sunny."))
  runner <- InMemoryRunner(LlmAgent("w", model = Some(llm), tools = List(weather)))
  ...
  sent   <- llm.requests // what the agent sent, request by request
} yield ...
```

## Build

```
sbt +test                 # everything on 2.13 and 3, except the Claude adapter (2.13 only)
sbt examples/run          # the TravelDesk demo on Claude; needs ANTHROPIC_API_KEY
sbt "examples/run openai" # the same on OpenAI or a compatible server; needs OPENAI_MODEL (+ OPENAI_BASE_URL / OPENAI_API_KEY)
sbt "examples/runMain adk4s.examples.Smoke http://127.0.0.1:8080/v1 <model> @messages.txt"
                          # a scripted conversation with the desk on a compatible server, every event printed
sbt "examples/runMain adk4s.examples.McpCashier http://127.0.0.1:8080/v1 <model> @messages.txt"
                          # an agent on an MCP server's tools over HTTP, its spans printed to the console
```

What is ported, what changed and what is missing: [PORTING.md](PORTING.md).

## License

Apache 2.0, as ADK Java. See [LICENSE](LICENSE) and [NOTICE](NOTICE).
