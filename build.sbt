// adk4s: a Scala port of Google's Agent Development Kit for Java (github.com/google/adk-java),
// rebuilt on Cats Effect 3 and fs2 instead of RxJava.

ThisBuild / organization := "io.github.zakariahere"
ThisBuild / version      := "0.1.0-SNAPSHOT"
ThisBuild / licenses     := Seq("Apache-2.0" -> url("https://www.apache.org/licenses/LICENSE-2.0"))
ThisBuild / description  := "Agent Development Kit for Scala, on Cats Effect and fs2"
ThisBuild / homepage     := Some(url("https://github.com/zakariahere/adk4s"))
ThisBuild / scmInfo      := Some(ScmInfo(url("https://github.com/zakariahere/adk4s"), "scm:git:https://github.com/zakariahere/adk4s.git"))
ThisBuild / developers   := List(Developer("zakariahere", "Zakaria Bouazza", "", url("https://github.com/zakariahere")))

val Scala213 = "2.13.18"
val Scala3   = "3.3.8" // the LTS line

ThisBuild / scalaVersion       := Scala213
ThisBuild / crossScalaVersions := Seq(Scala213, Scala3)

val V = new {
  val cats            = "2.13.0"
  val catsEffect      = "3.7.1"
  val fs2             = "3.16.0"
  val circe           = "0.14.17"
  val anthropic4s     = "1.1.0"
  val http4s          = "0.23.39"
  val otel4s          = "1.2.0"
  val otelJava        = "1.68.0"
  val whiskers        = "0.2.0"
  val munit           = "1.3.6"
  val munitCatsEffect = "2.2.1"
}

val commonSettings = Seq(
  scalacOptions ++= Seq("-deprecation", "-feature", "-unchecked", "-encoding", "UTF-8"),
  scalacOptions ++= {
    if (scalaBinaryVersion.value == "2.13") Seq("-Xsource:3-cross", "-Wunused:imports", "-Wvalue-discard")
    else Seq("-Wunused:imports")
  },
  libraryDependencies ++= Seq(
    "org.scalameta" %% "munit"             % V.munit           % Test,
    "org.typelevel" %% "munit-cats-effect" % V.munitCatsEffect % Test
  )
)

lazy val root = project
  .in(file("."))
  .aggregate(core, testkit, tests, anthropic, openai, mcp, examples)
  .settings(publish / skip := true, crossScalaVersions := Nil)

// The runtime: content model, events, sessions, artifacts, memory, models, tools, agents, flows, runner, plugins.
lazy val core = project
  .in(file("core"))
  .settings(commonSettings)
  .settings(
    name := "adk4s-core",
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-core"    % V.cats,
      "org.typelevel" %% "cats-effect"  % V.catsEffect,
      "co.fs2"        %% "fs2-core"     % V.fs2,
      "io.circe"      %% "circe-core"   % V.circe,
      "io.circe"      %% "circe-parser" % V.circe,
      // The OpenTelemetry API only: spans and metrics are no-ops until the application passes a Telemetry.
      "org.typelevel" %% "otel4s-core-trace"   % V.otel4s,
      "org.typelevel" %% "otel4s-core-metrics" % V.otel4s
    )
  )

// A scripted model, for testing agents with no network and no key.
lazy val testkit = project
  .in(file("testkit"))
  .dependsOn(core)
  .settings(commonSettings)
  .settings(name := "adk4s-testkit")

// The behaviour suite of core, written against the testkit. Not published.
lazy val tests = project
  .in(file("tests"))
  .dependsOn(core, testkit)
  .settings(commonSettings)
  .settings(
    publish / skip := true,
    libraryDependencies += "org.typelevel" %% "otel4s-oteljava-testkit" % V.otel4s % Test
  )

// Claude models through anthropic4s. Scala 2.13 only, as anthropic4s is.
lazy val anthropic = project
  .in(file("anthropic"))
  .dependsOn(core, testkit % Test)
  .settings(commonSettings)
  .settings(
    name               := "adk4s-anthropic",
    crossScalaVersions := Seq(Scala213),
    libraryDependencies ++= Seq(
      "io.github.zakariahere" %% "anthropic4s"         % V.anthropic4s,
      "io.github.zakariahere" %% "anthropic4s-testkit" % V.anthropic4s % Test
    )
  )

// OpenAI and OpenAI-compatible servers (Ollama, LM Studio, llama-server, vLLM, OpenRouter) over Chat Completions.
lazy val openai = project
  .in(file("openai"))
  .dependsOn(core, testkit % Test)
  .settings(commonSettings)
  .settings(
    name := "adk4s-openai",
    libraryDependencies ++= Seq(
      "org.http4s" %% "http4s-ember-client" % V.http4s,
      "org.http4s" %% "http4s-circe"        % V.http4s,
      "org.http4s" %% "http4s-dsl"          % V.http4s % Test
    )
  )

// The tools of MCP servers (stdio or Streamable HTTP) as an ADK toolset, through whiskers.
lazy val mcp = project
  .in(file("mcp"))
  .dependsOn(core, testkit % Test)
  .settings(commonSettings)
  .settings(
    name := "adk4s-mcp",
    libraryDependencies ++= Seq(
      "io.github.zakariahere" %% "whiskers"        % V.whiskers,
      "io.github.zakariahere" %% "whiskers-http4s" % V.whiskers
    )
  )

// Runnable examples. Scala 2.13 only, because they use Claude.
lazy val examples = project
  .in(file("examples"))
  .dependsOn(anthropic, openai, mcp)
  .settings(commonSettings)
  .settings(
    publish / skip     := true,
    crossScalaVersions := Seq(Scala213),
    libraryDependencies ++= Seq(
      "org.slf4j"        % "slf4j-nop"                               % "1.7.36",
      "org.typelevel"   %% "otel4s-oteljava"                         % V.otel4s,
      "io.opentelemetry" % "opentelemetry-sdk-extension-autoconfigure" % V.otelJava,
      "io.opentelemetry" % "opentelemetry-exporter-otlp"               % V.otelJava,
      "io.opentelemetry" % "opentelemetry-exporter-logging"            % V.otelJava
    ),
    run / fork         := true,
    run / connectInput := true,
    run / javaOptions ++= Seq("-Dfile.encoding=UTF-8", "-Dstdout.encoding=UTF-8")
  )
