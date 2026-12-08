name := "webjars"

scalaVersion := "3.10.1"

// To build against a zio-git or zio-mavencentral checkout (../../zio-git, ../../zio-mavencentral) instead of its release,
// list it in the gitignored .local-deps (sbt-local-deps).
libraryDependencies ++= Seq(
  "com.jamesward" %% "zio-git"          % "0.0.3",
  "com.jamesward" %% "zio-mavencentral" % "0.19.0",
)

// Lock down the primary launcher so `bin/webjars` keeps booting the server
// `Main` even though we now ship a second main class. sbt-native-packager
// auto-generates `bin/deploy` from `webjars.Deploy` because of multiple
// discovered main classes — we don't need a custom mapping for it.
Compile / mainClass := Some("webjars.Main")

val zioStreamsCompressVersion = "3.0.1"

libraryDependencies ++= Seq(
  "dev.zio" %% "zio-config-typesafe"          % "4.1.2",
  "dev.zio" %% "zio-logging-slf4j2-bridge"    % "2.5.5",
  "dev.zio" %% "zio-redis"                    % "1.3.3",
  "dev.zio" %% "zio-cache"                    % "0.4.1",
  "com.jamesward" %% "zio-http-guard"         % "0.1.0",
  // Keep on the version zio-mavencentral is built against (0.16.0: 0.10.6):
  // rezilience minor releases aren't binary compatible.
  "nl.vroste"      %% "rezilience"             % "0.10.6",

  "dev.zio" %% "zio-streams-compress-tar"     % zioStreamsCompressVersion,
  "dev.zio" %% "zio-streams-compress-zip"     % zioStreamsCompressVersion,
  "dev.zio" %% "zio-streams-compress-gzip"    % zioStreamsCompressVersion,

  // WebJars
  //  • `WebJar` scope — version source for the generated locator (build-time only).
  //  • `Sass`   scope — SCSS sources made available to sbt-sass at compile-time.
  //  • `Test`   scope — JAR present at runtime in reStartTest (local /webjars/).
  // Prod jar contains none of these; URLs are baked at build time.
  "org.webjars.npm" % "bootstrap"                 % "5.3.9"   % Set(WebJar, Test, Sass),
  "org.webjars"     % "highlightjs"               % "11.11.1" % Set(WebJar, Test),

  "dev.zio" %% "zio-test-sbt"                 % ("dev.zio" %% "zio").version % Test,
  "dev.zio" %% "zio-http-testkit"             % ("dev.zio" %% "zio-http").version % Test,
  // Keep derived codecs and Chekhov on the same zio-schema/zio-json line.
  "dev.zio" %% "zio-schema-json"               % "1.9.2",
  "com.dimafeng" %% "testcontainers-scala-core" % "0.44.1" % Test,
  "rocks.earlyeffect" %% "chekhov-zio-test"   % "0.1.3" % Test,

  "com.jamesward" % "skills" % "0.0.30" % Skills,
)

fork := true

// JDK 25: netty-epoll initialization touches `sun.misc.Unsafe`, which is
// restricted by default in JDK 25+. Allow it explicitly so the zio-http
// server boots. Also silences the matching warnings from netty/scala-library.
javaOptions ++= Seq(
  "--enable-native-access=ALL-UNNAMED",
  "--sun-misc-unsafe-memory-access=allow",
)

scalacOptions ++= Seq(
  "-explain",
  "-feature",
  "-Werror",
  "-Wunused:implicits",
  "-Wunused:locals",
  "-Wunused:privates",
  "-Wconf:msg=Implicit parameters should be provided with a `using` clause:s",
  "-Wconf:msg=The method `apply` is inserted:s",
  "-Wconf:msg=Flag .* set repeatedly:s",
)

Compile / packageDoc / publishArtifact := false

Compile / doc / sources := Seq.empty

//// Boot the full server with the same testcontainer-backed valkey + literal
//// test config used by the unit-test layer. Useful for live smoke tests
//// (`test-integration.sh`) and for `Test/runReload` below.
//@transient lazy val runTest = taskKey[Unit]("run WebJarsTestApp")
//
//runTest := (Test / runMain).toTask(" webjars.WebJarsTestApp").value

Test / mainClass := Some("webjars.WebJarsTestApp")

enablePlugins(JavaAppPackaging)

skillsJarsOutputDir := Some(file(".kiro/skills"))

