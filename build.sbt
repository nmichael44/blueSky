val scalaVer: String = "3.10.1"

val catsEffectVersion: String = "3.7.1"
val fs2Version: String = "3.12.0"
val munitVersion: String = "1.2.3"
val munitCatsEffectVersion: String = "2.1.0"
val munitScalaCheckVersion: String = "1.1.0"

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

lazy val engine = project
  .in(file("modules/engine"))
  .dependsOn(core)
  .settings(
    name := "bluesky-engine",
    commonSettings,
    effectSettings,
  )

lazy val ai = project
  .in(file("modules/ai"))
  .dependsOn(core, engine)
  .settings(
    name := "bluesky-ai",
    commonSettings,
    effectSettings,
  )

lazy val renderer = project
  .in(file("modules/renderer"))
  .dependsOn(core, engine)
  .settings(
    name := "bluesky-renderer",
    commonSettings,
    effectSettings,
  )

lazy val app = project
  .in(file("modules/app"))
  .dependsOn(core, engine, ai, renderer)
  .settings(
    name := "bluesky-app",
    commonSettings,
    effectSettings,
  )

lazy val root = project
  .in(file("."))
  .aggregate(core, engine, ai, renderer, app)
  .settings(
    name := "blueSky",
    publish / skip := true,
  )

addCommandAlias("z", "Test/compile")
addCommandAlias("x", "test")
