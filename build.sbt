import sbtcrossproject.CrossPlugin.autoImport.{crossProject, CrossType}

val scala3Version     = "3.10.1"
val ironVersion       = "3.3.2"
val circeVersion      = "0.14.16"
val catsEffectVersion = "3.7.0"
val http4sVersion     = "0.23.37"
val otel4sVersion     = "1.1.0"
val munitVersion      = "1.3.5"
val munitCeVersion    = "2.2.0"
val munitScalacheckVersion = "1.3.1" // property tests (scalacheck 1.20) on JVM, Native and JS
val fs2Version        = "3.13.0"
val log4catsVersion   = "2.8.0"   // what http4s 0.23.37 depends on

// Shared cross-platform ScalaCheck law harness (JVM, Native, JS) wired via
// unmanagedSourceDirectories so published POMs never reference an unpublished testkit.
val pureLawSettings = Seq(
  libraryDependencies += "org.scalameta" %% "munit-scalacheck" % munitScalacheckVersion % Test,
  Test / unmanagedSourceDirectories += (LocalRootProject / baseDirectory).value / "test-support" / "pure"
)

val effectLawSettings = pureLawSettings ++ Seq(
  libraryDependencies += "org.typelevel" %% "cats-effect-testkit" % catsEffectVersion % Test,
  Test / unmanagedSourceDirectories += (LocalRootProject / baseDirectory).value / "test-support" / "effect"
)

// http4s depends on SLF4J 1.7 (through log4cats-slf4j) with no backend, which
// prints a "StaticLoggerBinder" warning in every suite that starts Ember. Tests
// only: published POMs leave the backend to the application.
val slf4jNopTest = "org.slf4j" % "slf4j-nop" % "1.7.36" % Test

// Publishing metadata. sbt-ci-release forbids `version`, `publishTo`,
// `publishMavenStyle` and `credentials` here: the version comes from the git
// tag via sbt-dynver, and the destination from the plugin.
inThisBuild(
  List(
    organization := "io.github.danbills",
    homepage     := Some(uri("https://github.com/danbills/iron-mcp")),
    licenses     := List("Apache-2.0" -> uri("https://www.apache.org/licenses/LICENSE-2.0")),
    developers := List(
      Developer(
        id = "danbills",
        name = "Dan Billings",
        email = "dan@megamote.com",
        url = uri("https://github.com/danbills")
      )
    ),
    scmInfo := Some(
      ScmInfo(
        uri("https://github.com/danbills/iron-mcp"),
        "scm:git:https://github.com/danbills/iron-mcp.git",
        Some("scm:git:git@github.com:danbills/iron-mcp.git")
      )
    ),
    versionScheme := Some("early-semver"),
    // sbt 2 uploads to the Sonatype Central Portal itself: `publishSigned`
    // writes a signed bundle into localStaging, then `sonaUpload` /
    // `sonaRelease` push it. Credentials come from SONATYPE_USERNAME /
    // SONATYPE_PASSWORD in the environment.
    publishTo := {
      val snapshots = "https://central.sonatype.com/repository/maven-snapshots/"
      if (isSnapshot.value) Some("central-snapshots".at(snapshots)) else localStaging.value
    }
  )
)

ThisBuild / scalaVersion := scala3Version

ThisBuild / scalacOptions ++= Seq(
  "-deprecation",
  "-feature",
  "-unchecked",
  "-Wunused:all",
  "-Wvalue-discard",
  "-Werror"
)

// No `Option.get`, in library code or tests: it throws on `None`. Handle the
// `None`, or in a test fail with what was missing (`getOrElse(fail(...))`).
ThisBuild / wartremoverErrors := Seq(Wart.OptionPartial)

// No reflection anywhere in this build: every codec is derived at compile time
// from a Mirror, so the whole thing survives Scala Native and GraalVM
// native-image with no reachability metadata.

// The wire types (`ironmcp.protocol`) and the JSON Schema derivation
// (`ironmcp.schema`): circe and Iron only, so they also build for Scala.js,
// where MCP Apps Views (`appsView`) use the server's own types.
lazy val protocol = crossProject(JVMPlatform, NativePlatform, JSPlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/protocol"))
  .settings(pureLawSettings)
  .settings(
    name        := "iron-mcp-protocol",
    description := "The Model Context Protocol's wire types (revision 2026-07-28) and JSON Schema derived from " +
      "Iron refinement types, for the JVM, Scala Native and Scala.js.",
    libraryDependencies ++= Seq(
      "io.github.iltotore" %% "iron"         % ironVersion,
      "io.github.iltotore" %% "iron-circe"   % ironVersion,
      "io.circe"           %% "circe-core"   % circeVersion,
      "io.circe"           %% "circe-parser" % circeVersion,
      "org.scalameta"      %% "munit"        % munitVersion % Test
    )
  )

lazy val core = crossProject(JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/core"))
  .dependsOn(protocol % "compile->compile;test->test") // test->test: the property suites share WireGen
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-core",
    description := "A Model Context Protocol server for Scala 3 — protocol revision 2026-07-28, " +
      "with Iron refinement types, compile-time derived JSON Schema, and no reflection.",
    libraryDependencies ++= Seq(
      "org.typelevel"      %% "cats-effect"       % catsEffectVersion,
      "co.fs2"             %% "fs2-io"            % fs2Version,
      "org.scalameta"      %% "munit"             % munitVersion   % Test,
      "org.typelevel"      %% "munit-cats-effect" % munitCeVersion % Test
    )
  )
  .jvmSettings(
    // scripts/coverage.sh turns coverage on for coreJVM alone; below 100% fails the report
    coverageMinimumStmtTotal   := 100,
    coverageMinimumBranchTotal := 100,
    coverageFailOnMinimum      := true
  )

lazy val mcpbTools = settingKey[Seq[Mcpb.Tool]]("The tools an MCP Bundle's manifest lists; checked against the linked server")
lazy val mcpb      = taskKey[File]("Links the server and packs it as an MCP Bundle (.mcpb, manifest 0.3)")

lazy val demo = crossProject(JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/demo"))
  .dependsOn(core)
  .settings(
    name := "iron-mcp-demo",
    Compile / mainClass := Some("ironmcp.demo.Main"),
    publish / skip := true
  )
  .nativeSettings(
    // `demoNative/mcpb`: the native binary as a one-file MCP Bundle (Handbook §5.5).
    mcpbTools := Seq(
      Mcpb.Tool("greet", "Greet someone, one to ten times."),
      Mcpb.Tool("long_operation", "Simulates work for a few seconds, reporting progress each second.")
    ),
    mcpb := Def.uncached {
      val binary = fileConverter.value.toPath((Compile / nativeLink).value)
      val manifest = Mcpb.Manifest(
        name = "iron-mcp-demo",
        displayName = "iron-mcp demo",
        version = version.value,
        description = "The iron-mcp demo server: typed tools with schemas derived from Iron refinement types.",
        author = "Dan Billings",
        license = "Apache-2.0",
        homepage = homepage.value.map(_.toString),
        binaryName = "iron-mcp-demo",
        tools = mcpbTools.value
      )
      val out = target.value / s"iron-mcp-demo-${Mcpb.semver(version.value)}.mcpb"
      Mcpb.pack(manifest, binary, target.value / "mcpb", out)
      streams.value.log.info(s"MCP Bundle: $out")
      out
    }
  )

// Streamable HTTP. JVM-only: http4s ember does not run on Scala Native.
/** A stdio server with every capability MCP Inspector's CLI can drive (tools, resources and templates, prompts,
  * completions): what it/ (scripts/it.sh) tests end to end, in the 2026-07-28 protocol era. Not published.
  */
lazy val fixture = crossProject(JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/fixture"))
  .dependsOn(core)
  .settings(
    name := "iron-mcp-fixture",
    Compile / mainClass := Some("ironmcp.fixture.Main"),
    publish / skip := true
  )
  .nativeSettings(nativeConfig ~= (_.withBaseName("iron-mcp-fixture")))

lazy val http = (project in file("modules/http"))
  .dependsOn(core.jvm)
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-http",
    description := "Streamable HTTP (revision 2026-07-28, stateless) for iron-mcp, server and client, on http4s ember.",
    libraryDependencies ++= Seq(
      "org.http4s"    %% "http4s-ember-server" % http4sVersion,
      "org.http4s"    %% "http4s-ember-client" % http4sVersion,
      "org.typelevel" %% "log4cats-core"       % log4catsVersion,
      "org.typelevel" %% "log4cats-testing"    % log4catsVersion % Test,
      "org.scalameta" %% "munit"               % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect"   % munitCeVersion % Test,
      slf4jNopTest
    )
  )

lazy val otel = (project in file("modules/otel"))
  .dependsOn(core.jvm, http)
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-otel",
    description := "OpenTelemetry instrumentation for iron-mcp, adhering to MCP GenAI semantic conventions, with W3C trace propagation, error ladder metrics, and cost histograms.",
    libraryDependencies ++= Seq(
      "org.typelevel"    %% "otel4s-core"               % otel4sVersion,
      "org.typelevel"    %% "otel4s-oteljava"           % otel4sVersion,
      "io.opentelemetry" %  "opentelemetry-sdk-testing" % "1.64.0"       % Test,
      "org.scalameta"    %% "munit"                     % munitVersion   % Test,
      "org.typelevel"    %% "munit-cats-effect"         % munitCeVersion % Test,
      slf4jNopTest
    )
  )

// An event-sourced state with a single writer, and a journal of its events on
// disk (JVM). Nothing MCP in it: cats-effect and circe only, so a library that
// is not an MCP server (dags) can keep its own state the way tasks do.
lazy val eventlog = crossProject(JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/eventlog"))
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-eventlog",
    description := "An event-sourced state with one writer and group commit, journaled to disk; what iron-mcp's durable tasks are built on.",
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-effect"       % catsEffectVersion,
      "io.circe"      %% "circe-core"        % circeVersion,
      "io.circe"      %% "circe-parser"      % circeVersion,
      "org.scalameta" %% "munit"             % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect" % munitCeVersion % Test
    )
  )

lazy val tasks = crossProject(JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/tasks"))
  .dependsOn(core, eventlog)
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-tasks",
    description := "The Tasks extension (io.modelcontextprotocol/tasks, SEP-2663) for iron-mcp, client and server.",
    libraryDependencies ++= Seq(
      "org.scalameta" %% "munit"             % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect" % munitCeVersion % Test
    )
  )

lazy val events = crossProject(JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/events"))
  .dependsOn(core, eventlog)
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-events",
    description := "The Events extension (io.modelcontextprotocol/events, SEP-3415) for iron-mcp, client and server.",
    libraryDependencies ++= Seq(
      "org.scalameta" %% "munit"             % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect" % munitCeVersion % Test
    )
  )

lazy val eventsHttp = (project in file("modules/events-http"))
  .dependsOn(events.jvm, http)
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-events-http",
    description := "Streamable HTTP and webhook delivery/receiver support for iron-mcp-events (SEP-3415).",
    libraryDependencies ++= Seq(
      "org.scalameta" %% "munit"             % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect" % munitCeVersion % Test,
      slf4jNopTest
    )
  )

lazy val skills = crossProject(JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/skills"))
  .dependsOn(core)
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-skills",
    description := "MCP Skills extension (io.modelcontextprotocol/skills) for iron-mcp: skill:// catalog, listing, and retrieval.",
    libraryDependencies ++= Seq(
      "io.circe" %% "circe-yaml-scalayaml" % "0.16.1",
      "org.scalameta" %% "munit" % munitVersion % Test,
      "org.typelevel" %% "munit-cats-effect" % munitCeVersion % Test
    )
  )

lazy val serverCard = (project in file("modules/server-card"))
  .dependsOn(core.jvm, http)
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-server-card",
    description := "MCP Server Cards (SEP-2127, io.modelcontextprotocol/server-card) for iron-mcp: typed wire models, builder, http4s routes, and discovery client.",
    libraryDependencies ++= Seq(
      "org.scalameta" %% "munit"             % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect" % munitCeVersion % Test,
      slf4jNopTest
    )
  )

lazy val decisions = crossProject(JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/decisions"))
  .dependsOn(core, skills, tasks, events)
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-decisions",
    description := "System-1 branded decision algebra, wire codec, and MCP control-plane guards and routers for iron-mcp.",
    libraryDependencies ++= Seq(
      "org.scalameta" %% "munit"             % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect" % munitCeVersion % Test
    )
  )

lazy val decisionsHttp = (project in file("modules/decisions-http"))
  .dependsOn(decisions.jvm, http)
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-decisions-http",
    description := "Streamable HTTP System-1 decision client for iron-mcp-decisions on http4s.",
    libraryDependencies ++= Seq(
      "org.scalameta" %% "munit"             % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect" % munitCeVersion % Test,
      slf4jNopTest
    )
  )

// MCP Apps (io.modelcontextprotocol/ui): metadata and a View resource provider.
// Pure protocol, so it cross-builds like core.
lazy val apps = crossProject(JVMPlatform, NativePlatform)
  .crossType(CrossType.Pure)
  .in(file("modules/apps"))
  .dependsOn(core)
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-apps",
    description := "MCP Apps (io.modelcontextprotocol/ui) for iron-mcp: tools linked to ui:// HTML Views.",
    libraryDependencies ++= Seq(
      "org.scalameta" %% "munit"             % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect" % munitCeVersion % Test
    )
  )

// MCP Apps Views in Scala.js: the View's side of the Apps protocol (JSON-RPC
// over postMessage with the host), on the same wire types as the server.
lazy val appsView = (project in file("modules/apps-view"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(protocol.js)
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-apps-view",
    description := "MCP Apps (io.modelcontextprotocol/ui) Views in Scala.js: the View side of the Apps protocol, on cats-effect and fs2.",
    libraryDependencies ++= Seq(
      "org.scala-js"  %% "scalajs-dom"       % "2.8.1",
      "io.circe"      %% "circe-scalajs"     % circeVersion,
      "org.typelevel" %% "cats-effect"       % catsEffectVersion,
      "co.fs2"        %% "fs2-core"          % fs2Version,
      "org.scalameta" %% "munit"             % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect" % munitCeVersion % Test
    )
  )

lazy val auth = (project in file("modules/auth"))
  .dependsOn(core.jvm, http, skills.jvm % "test->compile")
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-auth",
    description := "OAuth 2.1 and Step-Up authorization for iron-mcp (RFC 9728, RFC 8707, RFC 6750, SEP-2350) with Keycloak coordination.",
    libraryDependencies ++= Seq(
      "org.http4s"    %% "http4s-ember-server" % http4sVersion,
      "org.http4s"    %% "http4s-ember-client" % http4sVersion,
      "org.http4s"    %% "http4s-circe"        % http4sVersion,
      "org.http4s"    %% "http4s-dsl"          % http4sVersion  % Test,  // the fake authorization server
      "org.scalameta" %% "munit"               % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect"   % munitCeVersion % Test,
      slf4jNopTest
    )
  )

lazy val otelAuth = (project in file("modules/otel-auth"))
  .dependsOn(otel, auth)
  .settings(effectLawSettings)
  .settings(
    name        := "iron-mcp-otel-auth",
    description := "Authorization decisions from iron-mcp-auth as OpenTelemetry metrics and span events.",
    libraryDependencies ++= Seq(
      "io.opentelemetry" %  "opentelemetry-sdk-testing" % "1.64.0"       % Test,
      "org.scalameta"    %% "munit"                     % munitVersion   % Test,
      "org.typelevel"    %% "munit-cats-effect"         % munitCeVersion % Test,
      slf4jNopTest
    )
  )

lazy val docs = (project in file("modules/docs"))
  .dependsOn(core.jvm, http, auth, tasks.jvm, events.jvm, eventsHttp, apps.jvm, skills.jvm, serverCard)
  .settings(
    name := "iron-mcp-docs",
    publish / skip := true,
    fork := true,
    libraryDependencies ++= Seq(
      "org.typelevel" %% "cats-free" % "2.13.0",
      "org.scalameta"  %% "mdoc"            % "2.9.2",
      "org.scala-lang" %% "scala3-compiler" % scala3Version
    ),
    dependencyOverrides += "org.scala-lang" %% "scala3-compiler" % scala3Version
  )

lazy val weather = (project in file("modules/weather"))
  .dependsOn(core.jvm)
  .settings(
    name := "iron-mcp-weather",
    Compile / mainClass := Some("ironmcp.weather.Main"),
    publish / skip := true,
    // A real-world example that calls out over HTTP, so it is JVM-only:
    // the ember client does not run on Scala Native.
    libraryDependencies ++= Seq(
      "org.http4s"    %% "http4s-ember-client" % http4sVersion,
      "org.http4s"    %% "http4s-circe"        % http4sVersion,
      // Tools are programs over an algebra of the API's requests (see NwsOp).
      "org.typelevel" %% "cats-free"           % "2.13.0",
      "org.scalameta" %% "munit"               % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect"   % munitCeVersion % Test,
      slf4jNopTest
    )
  )

lazy val nasa = (project in file("modules/nasa"))
  .dependsOn(core.jvm)
  .settings(
    name := "iron-mcp-nasa",
    Compile / mainClass := Some("ironmcp.nasa.Main"),
    publish / skip := true,
    // A real-world example that calls out over HTTP, so it is JVM-only:
    // the ember client does not run on Scala Native.
    libraryDependencies ++= Seq(
      "org.http4s"    %% "http4s-ember-client" % http4sVersion,
      "org.http4s"    %% "http4s-circe"        % http4sVersion,
      // Tools are programs over an algebra of the API's requests (see ApodOp).
      "org.typelevel" %% "cats-free"           % "2.13.0",
      "org.scalameta" %% "munit"               % munitVersion   % Test,
      "org.typelevel" %% "munit-cats-effect"   % munitCeVersion % Test,
      slf4jNopTest
    )
  )

// The MCP Apps probe: a server whose one View reports what its host supports
// (`appsProbe/run`; `appsProbe/run stdio`). The View is Scala.js, linked and
// inlined into the page the server serves.
lazy val appsProbeView = (project in file("modules/apps-probe/view"))
  .enablePlugins(ScalaJSPlugin)
  .dependsOn(appsView)
  .settings(
    name                            := "iron-mcp-apps-probe-view",
    publish / skip                  := true,
    scalaJSUseMainModuleInitializer := true
  )

lazy val appsProbe = (project in file("modules/apps-probe/server"))
  .dependsOn(apps.jvm, http)
  .settings(
    name                := "iron-mcp-apps-probe",
    publish / skip      := true,
    Compile / mainClass := Some("ironmcp.appsprobe.Main"),
    Compile / resourceGenerators += Def.task {
      Def.uncached { // sbt 2: a task returning files is not cached
        val _      = (appsProbeView / Compile / fullLinkJS).value
        val linked = (appsProbeView / Compile / fullLinkJS / scalaJSLinkerOutputDirectory).value / "main.js"
        val out    = (Compile / resourceManaged).value / "apps-probe" / "view.js"
        IO.copyFile(linked, out)
        Seq(out)
      }
    }.taskValue
  )

lazy val root = (project in file("."))
  .aggregate(
    protocol.jvm, protocol.native, protocol.js, core.jvm, core.native, demo.jvm, demo.native, fixture.jvm, fixture.native, http, weather, nasa, otel, auth, otelAuth,
    eventlog.jvm, eventlog.native, tasks.jvm, tasks.native, events.jvm, events.native, eventsHttp, apps.jvm, apps.native, skills.jvm, skills.native, serverCard,
    decisions.jvm, decisions.native, decisionsHttp, appsView, appsProbeView, appsProbe
  )
  .settings(name := "iron-mcp", publish / skip := true)
