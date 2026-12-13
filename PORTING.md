# Porting notes: adk-java → adk4s

Upstream: `google/adk-java` at `da1c35d` (1.16.1-SNAPSHOT, 11 Dec 2026). `core` alone is about 77k lines of Java on
RxJava 3. adk4s ports the runtime that classic ADK apps use and leaves the rest for later (see the end).

## How the Java maps to Scala

| Java (RxJava) | adk4s (Cats Effect 3 / fs2) |
|---|---|
| `Flowable<Event>` | `fs2.Stream[IO, Event]` |
| `Single<T>` / `Maybe<T>` / `Completable` | `IO[T]` / `IO[Option[T]]` / `IO[Unit]` |
| `com.google.genai.types.*` (`Content`, `Part`, ...) | `adk4s.types` (same shape, circe `JsonObject` for args and responses) |
| genai `Schema` | JSON Schema as circe `Json`, built with `adk4s.types.Schema` |
| `Map<String, Object>` state | `Map[String, Json]` |
| `State.REMOVED` | `Json.Null` in a state delta |
| `BaseAgent.parentAgent()` (mutable pointer) | `AgentTree.parentOf(agent)`; agents are immutable case classes |
| mutable `InvocationContext` / `Session` | immutable `InvocationContext` with `Ref`s for the live session, the end-invocation flag and the LLM-call counter |
| `PersistBarrier` | not needed: streams are pulled, so a step runs only after the runner has persisted the previous event |
| `LlmRegistry` (static, global) | `LlmRegistry` value; agents usually hold a `BaseLlm` directly |
| `FunctionTool.create(Method)` (reflection) | `FunctionTool[A: Decoder, B: Encoder](name, description, schema)(f)` |
| builder + `LlmRequest.Builder` mutated by callbacks | `ModelCall.Proceed(request)` / `ModelCall.Respond(response)` |

| Upstream class | adk4s |
|---|---|
| `agents.BaseAgent`, `LlmAgent`, `SequentialAgent`, `ParallelAgent`, `LoopAgent` | `adk4s.agents.*` |
| `agents.InvocationContext`, `ReadonlyContext`, `CallbackContext`, `RunConfig`, `Callbacks` | `adk4s.agents.*` (`StateView` is the delta-tracking state) |
| `events.Event`, `EventActions` | `adk4s.events.*` |
| `sessions.BaseSessionService`, `InMemorySessionService`, `Session`, `State` | `adk4s.sessions.*` |
| `artifacts.BaseArtifactService`, `InMemoryArtifactService` | `adk4s.artifacts.*` |
| `memory.BaseMemoryService`, `InMemoryMemoryService` | `adk4s.memory.*` |
| `models.BaseLlm`, `LlmRequest`, `LlmResponse`, `LlmRegistry` | `adk4s.models.*` |
| `models.Claude` | `adk4s.anthropic.AnthropicLlm` (over anthropic4s, Scala 2.13 only) |
| `integrations/langchain4j`, `spring-ai` (for non-Gemini models) | `adk4s.openai.OpenAiLlm` (Chat Completions over http4s, 2.13 and 3) |
| `tools.mcp.McpToolset`, `McpTool`, `CallToolResultMapper` | `adk4s.mcp.*` (on whiskers: MCP 2026-07-28, and 2025 servers through its client; stdio and Streamable HTTP) |
| `telemetry.Tracing`, `Instrumentation`, `Metrics` | `adk4s.telemetry.Telemetry` (otel4s; same span and attribute names, so ADK trace viewers read them) |
| `tools.BaseTool`, `BaseToolset`, `ToolContext`, `FunctionTool`, `AgentTool`, `ExitLoopTool`, `LoadMemoryTool` | `adk4s.tools.*` |
| `flows.llmflows.BaseLlmFlow` + `SingleFlow` + `AutoFlow` | `adk4s.flows.LlmFlow` |
| `Basic`, `Instructions`, `Identity`, `Contents`, `AgentTransfer`, `Functions`, `Fencing` | `adk4s.flows.*` |
| `runner.Runner`, `InMemoryRunner` | `adk4s.runner.*` |
| `plugins.BasePlugin`, `PluginManager` | `adk4s.plugins.*` |

## Deliberate differences

- **Unknown tool**: Java skips the call with a warning and Python raises. adk4s answers it with an error
  response, so the model can correct itself.
- **Invalid tool arguments**: an error response, as Python's `FunctionTool` does for missing arguments.
- **Agent names** must be unique in the tree, and are checked when a run starts.
- **`transfer_to_agent` checks its target.** Upstream transfers to any agent of the tree that the model names.
  adk4s accepts only the calling agent's transfer targets and answers other names with an error response.
- **`AgentTool` shares the caller's budget.** The nested run uses the caller's `RunConfig` (without streaming)
  and its LLM-call counter, so `maxLlmCalls` bounds the whole invocation.
- **System instruction** is a `String`, not a `Content`.
- **`includeContents = None`** is `IncludeContents.None`.
- **Telemetry is a value, not a global.** Upstream reads `GlobalOpenTelemetry`; here the application passes a
  `Telemetry` to the `Runner` (no-op by default), and an `AgentTool` hands it to the agent it runs. Context goes
  down through otel4s' fiber-local scope instead of upstream's `Tracing.withContext` transformers.
- **`call_llm` ends at the complete response**, before the tools it asks for run, so tool spans sit beside it
  under the agent's span rather than inside it.
- **Metrics**: only the two duration histograms are ported (`gen_ai.agent.invocation.duration`,
  `gen_ai.tool.execution.duration`), not the request/response size and workflow-step ones.
- **MCP tools**: `withToolNamePrefix` (from Python ADK) and the `structured` result mapper, which keeps MCP's
  `structuredContent`, are additions. The default mapper is upstream's `textOutput`.

## Not ported yet

From the largest to the smallest gap, roughly:

- **Workflow graph engine** (`workflow/*`, node modes `CHAT`/`TASK`/`SINGLE_TURN`, `TaskAgentTool`,
  `FinishTaskTool`, isolation scopes, resumability, `StepResume`)
- **Live / bidi streaming** (`runLive`, `LiveRequestQueue`, `BaseLlmConnection`, transcriptions)
- **Tool confirmation** (`ToolConfirmation`, `request_confirmation`) and **auth** (`requestedAuthConfigs` is only
  carried, never acted on)
- **Event compaction** and the context-cache processor
- **Code executors**, planners, `skills`, `classifiers`, `summarizer`
- **Gemini** model (google-genai), and Vertex AI, GCS and Firestore services
- **Agent config from YAML**, the dev server and UI, the Maven plugin, A2A
- **MCP**: SSE-only (2024) servers, MCP prompts and resources as tools, and answering a server's questions
  (elicitation) from the agent; build the `McpClient` yourself with an `InputHandler` for the last one
- **Schema derivation** for `FunctionTool` arguments (today the schema is written by hand)
