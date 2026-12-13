// adk4s: a Scala port of Google's Agent Development Kit for Java (github.com/google/adk-java),
// rebuilt on Cats Effect 3 and fs2 instead of RxJava.

ThisBuild / tlBaseVersion    := "0.1"
ThisBuild / description      := "Agent Development Kit for Scala, on Cats Effect and fs2"
ThisBuild / organization     := "io.github.zakariahere"
ThisBuild / organizationName := "adk4s contributors"
ThisBuild / startYear        := Some(2026)
ThisBuild / licenses         := Seq(License.Apache2)
ThisBuild / developers       := List(tlGitHubDev("zakariahere", "Zakaria Bouazza"))
// Maven Central requires url, scm, licenses and developers in every POM.
ThisBuild / homepage := Some(url("https://github.com/zakariahere/adk4s"))
ThisBuild / scmInfo  := Some(
  ScmInfo(url("https://github.com/zakariahere/adk4s"), "scm:git@github.com:zakariahere/adk4s.git")
)
// Releases are cut by pushing a `v*` tag (`tlCiRelease` signs and uploads to Maven Central);
// no snapshots are published from branches.
ThisBuild / tlCiReleaseBranches    := Seq.empty
ThisBuild / tlCiDependencyGraphJob := false

val Scala213 = "2.13.18"
val Scala3   = "3.3.8" // the LTS line

ThisBuild / scalaVersion               := Scala213
ThisBuild / crossScalaVersions         := Seq(Scala213, Scala3)
ThisBuild / githubWorkflowJavaVersions := Seq(JavaSpec.temurin("17"), JavaSpec.temurin("21"))
// adk4s-anthropic is Scala 2.13 only, so `++ 3 test` over the whole build would mix Scala 3 and 2.13 artifacts.
// CI therefore runs one job per JDK, and `+` (each module on its own Scala versions) for tests, MiMa and docs.
ThisBuild / githubWorkflowScalaVersions := Seq("2.13")
ThisBuild / githubWorkflowBuild         := (ThisBuild / githubWorkflowBuild).value.map {
  case step: WorkflowStep.Sbt =>
    step.withCommands(step.commands.map {
      case c @ ("test" | "mimaReportBinaryIssues" | "doc") => "+" + c
      case c                                               => c
    })
  case step => step
}
// Least privilege: the jobs only read the repository, and publishing uses the Sonatype secrets.
ThisBuild / githubWorkflowPermissions := Some(
  org.typelevel.sbt.gha.Permissions.Specify.defaultRestrictive
    .withPackages(org.typelevel.sbt.gha.PermissionValue.None)
)
ThisBuild / githubWorkflowEnv := Map.empty
// The one third-party action, which also runs in the job that holds the Sonatype and signing secrets, is pinned to
// a commit, so a moved tag cannot change what runs there. sbt/setup-sbt v1.6.0.
ThisBuild / githubWorkflowGeneratedCI := (ThisBuild / githubWorkflowGeneratedCI).value.map { job =>
  job.withSteps(job.steps.map {
    case step: WorkflowStep.Use =>
      step.ref match {
        case UseRef.Public("sbt", "setup-sbt", _) =>
          step.withRef(UseRef.Public("sbt", "setup-sbt", "95665340d6dfc3a033181b5434050fc8f64a0fa3"))
        case _ => step
      }
    case step => step
  })
}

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

// Most of core is ported from ADK for Java, so its files carry Google's notice too (see NOTICE).
val portedHeader = headerLicense := Some(
  HeaderLicense.Custom(
    """|Copyright 2026 adk4s contributors
       |Portions ported from ADK for Java (https://github.com/google/adk-java),
       |Copyright 2025 Google LLC.
       |
       |Licensed under the Apache License, Version 2.0 (the "License");
       |you may not use this file except in compliance with the License.
       |You may obtain a copy of the License at
       |
       |    http://www.apache.org/licenses/LICENSE-2.0
       |
       |Unless required by applicable law or agreed to in writing, software
       |distributed under the License is distributed on an "AS IS" BASIS,
       |WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
       |See the License for the specific language governing permissions and
       |limitations under the License.
       |""".stripMargin
  )
)

val commonSettings = Seq(
  scalacOptions ++= {
    if (scalaBinaryVersion.value == "2.13") Seq("-Xsource:3-cross") else Seq.empty
  },
  libraryDependencies ++= Seq(
    "org.scalameta" %% "munit"             % V.munit           % Test,
    "org.typelevel" %% "munit-cats-effect" % V.munitCatsEffect % Test
  )
)

lazy val root = project
  .in(file("."))
  .enablePlugins(NoPublishPlugin)
  .aggregate(core, testkit, tests, anthropic, openai, mcp, examples)
  // With no versions of its own, `+` follows each module's versions: anthropic is 2.13 only.
  .settings(crossScalaVersions := Nil, scalaVersion := Scala213)

// The runtime: content model, events, sessions, artifacts, memory, models, tools, agents, flows, runner, plugins.
lazy val core = project
  .in(file("core"))
  .settings(commonSettings, portedHeader)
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
  .enablePlugins(NoPublishPlugin)
  .dependsOn(core, testkit)
  .settings(commonSettings, portedHeader)
  .settings(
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
  .enablePlugins(NoPublishPlugin)
  .dependsOn(anthropic, openai, mcp)
  .settings(commonSettings)
  .settings(
    crossScalaVersions := Seq(Scala213),
    libraryDependencies ++= Seq(
      "org.slf4j"        % "slf4j-nop"                                 % "1.7.36",
      "org.typelevel"   %% "otel4s-oteljava"                           % V.otel4s,
      "io.opentelemetry" % "opentelemetry-sdk-extension-autoconfigure" % V.otelJava,
      "io.opentelemetry" % "opentelemetry-exporter-otlp"               % V.otelJava,
      "io.opentelemetry" % "opentelemetry-exporter-logging"            % V.otelJava
    ),
    run / fork         := true,
    run / connectInput := true,
    run / javaOptions ++= Seq("-Dfile.encoding=UTF-8", "-Dstdout.encoding=UTF-8")
  )
