val scalaVer: String = "3.10.1"

val catsEffectVersion: String = "3.7.1"
val fs2Version: String = "3.12.0"
val javafxVersion: String = "23.0.2"
val lwjglVersion: String = "3.4.3"
val munitVersion: String = "1.2.3"
val munitCatsEffectVersion: String = "2.1.0"
val munitScalaCheckVersion: String = "1.1.0"

val javafxClassifier: String =
  val os: String = System.getProperty("os.name").toLowerCase
  val arch: String = System.getProperty("os.arch").toLowerCase
  if os.startsWith("linux") then "linux"
  else if os.startsWith("mac") then if arch == "aarch64" then "mac-aarch64" else "mac"
  else if os.startsWith("windows") then "win"
  else throw new IllegalStateException(s"Unsupported OS for JavaFX: $os")

lazy val javafxDependencies: Seq[ModuleID] =
  Seq("base", "graphics", "controls").map: module =>
    ("org.openjfx" % s"javafx-$module" % javafxVersion).classifier(javafxClassifier)

val lwjglNativesClassifier: String =
  val os: String = System.getProperty("os.name").toLowerCase
  val arch: String = System.getProperty("os.arch").toLowerCase
  val isArm64: Boolean = arch == "aarch64" || arch == "arm64"
  if os.startsWith("windows") then if isArm64 then "natives-windows-arm64" else "natives-windows"
  else if os.startsWith("linux") then if isArm64 then "natives-linux-arm64" else "natives-linux"
  else if os.startsWith("mac") then if isArm64 then "natives-macos-arm64" else "natives-macos"
  else throw new IllegalStateException(s"Unsupported OS for LWJGL: $os")

lazy val lwjglDependencies: Seq[ModuleID] =
  Seq("lwjgl", "lwjgl-glfw", "lwjgl-opengl", "lwjgl-nanovg").flatMap: artifact =>
    Seq(
      "org.lwjgl" % artifact % lwjglVersion,
      ("org.lwjgl" % artifact % lwjglVersion).classifier(lwjglNativesClassifier),
    )

ThisBuild / version := "0.1.0-SNAPSHOT"
ThisBuild / organization := "bluesky"
ThisBuild / scalaVersion := scalaVer

lazy val commonSettings: Seq[Def.Setting[?]] = Seq(
  scalacOptions ++= Seq(
    "-deprecation",
    "-feature",
    "-unchecked",
    "-language:strictEquality",
    "-Yexplicit-nulls",
  ),
  libraryDependencies ++= Seq(
    "org.scalameta" %% "munit" % munitVersion % Test,
    "org.scalameta" %% "munit-scalacheck" % munitScalaCheckVersion % Test,
  ),
)

lazy val effectSettings: Seq[Def.Setting[?]] = Seq(
  libraryDependencies ++= Seq(
    "org.typelevel" %% "cats-effect" % catsEffectVersion,
    "co.fs2" %% "fs2-core" % fs2Version,
    "org.typelevel" %% "munit-cats-effect" % munitCatsEffectVersion % Test,
    "org.typelevel" %% "cats-effect-testkit" % catsEffectVersion % Test,
  ),
)

lazy val core = project
  .in(file("modules/core"))
  .settings(
    name := "bluesky-core",
    commonSettings,
  )

lazy val protocol = project
  .in(file("modules/protocol"))
  .dependsOn(core)
  .settings(
    name := "bluesky-protocol",
    commonSettings,
  )

lazy val transport = project
  .in(file("modules/transport"))
  .dependsOn(protocol)
  .settings(
    name := "bluesky-transport",
    commonSettings,
    effectSettings,
    libraryDependencies += "co.fs2" %% "fs2-io" % fs2Version,
  )

lazy val server = project
  .in(file("modules/server"))
  .dependsOn(core, protocol, transport)
  .settings(
    name := "bluesky-server",
    commonSettings,
    effectSettings,
    libraryDependencies += "co.fs2" %% "fs2-io" % fs2Version,
    Compile / run / fork := true,
    Compile / run / javaOptions += "-XX:+UseCompactObjectHeaders",
  )

lazy val engine = project
  .in(file("modules/engine"))
  .dependsOn(core, protocol, transport, server % "test->compile")
  .settings(
    name := "bluesky-engine",
    commonSettings,
    effectSettings,
    libraryDependencies += "co.fs2" %% "fs2-io" % fs2Version,
  )

lazy val ai = project
  .in(file("modules/ai"))
  .dependsOn(core, engine)
  .settings(
    name := "bluesky-ai",
    commonSettings,
    effectSettings,
  )

lazy val ui = project
  .in(file("modules/ui"))
  .dependsOn(core, engine)
  .settings(
    name := "bluesky-ui",
    commonSettings,
  )

lazy val renderer = project
  .in(file("modules/renderer"))
  .dependsOn(core, engine, ui)
  .settings(
    name := "bluesky-renderer",
    commonSettings,
    effectSettings,
    libraryDependencies ++= javafxDependencies,
  )

lazy val rendererGl = project
  .in(file("modules/renderer-gl"))
  .dependsOn(core, engine, ui)
  .settings(
    name := "bluesky-renderer-gl",
    commonSettings,
    effectSettings,
    libraryDependencies ++= lwjglDependencies,
  )

lazy val app = project
  .in(file("modules/app"))
  .dependsOn(core, protocol, engine, ai, ui, renderer, rendererGl)
  .settings(
    name := "bluesky-app",
    commonSettings,
    effectSettings,
    libraryDependencies ++= javafxDependencies,
    Compile / run / fork := true,
    Compile / run / javaOptions ++= Seq(
      "--enable-native-access=ALL-UNNAMED",
      "-XX:+UseCompactObjectHeaders",
    ),
  )

lazy val bench = project
  .in(file("modules/bench"))
  .dependsOn(core, engine)
  .settings(
    name := "bluesky-bench",
    commonSettings,
    effectSettings,
    Compile / run / fork := true,
    Compile / run / javaOptions += "-XX:+UseCompactObjectHeaders",
  )

lazy val runAll = inputKey[Unit](
  "Starts the Relay Server and two networked clients (Alice & Bob) in a shared room. " +
    "Extra args go to both clients, e.g. `runAll --renderer gl`.",
)

lazy val root = project
  .in(file("."))
  .aggregate(core, protocol, transport, engine, server, ai, ui, renderer, rendererGl, app, bench)
  .settings(
    name := "blueSky",
    publish / skip := true,
    runAll := Def.uncached {
      val clientArgs = complete.DefaultParsers.spaceDelimited("<client args>").parsed
      val conv = fileConverter.value
      val srvCp = (server / Compile / fullClasspath).value.map(a => conv.toPath(a.data))
      val srvJvmOpts = (server / Compile / run / javaOptions).value
      val appCp = (app / Compile / fullClasspath).value.map(a => conv.toPath(a.data))
      val appJvmOpts = (app / Compile / run / javaOptions).value
      bluesky.build.RunAllLauncher.launch(srvCp, srvJvmOpts, appCp, appJvmOpts, clientArgs, streams.value.log)
    },
  )

addCommandAlias("z", "Test/compile")
addCommandAlias("x", "test")
