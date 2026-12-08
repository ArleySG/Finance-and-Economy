
ThisBuild / organization := "finance.economy"
ThisBuild / version := "1.0.1"
ThisBuild / scalaVersion := "3.10.1"

lazy val root = (project in file("."))
  .settings(
    name := "Finance-and-Economy",

    Compile / scalaSource :=
      baseDirectory.value / "app",

    Compile / unmanagedResourceDirectories ++= Seq(
      baseDirectory.value / "resources",
      baseDirectory.value / "resourses"
    ),

    Compile / mainClass := Some("core.Main"),

    libraryDependencies ++= Seq(
      "org.xerial" % "sqlite-jdbc" % "3.49.1.0"
    ),

    scalacOptions ++= Seq(
      "-deprecation",
      "-feature",
      "-unchecked"
    ),

    Compile / run / fork := true,

    Compile / run / javaOptions ++= Seq(
      "--add-modules=jdk.httpserver"
    ),

    Test / parallelExecution := false
  )

addCommandAlias("start", "run")
addCommandAlias("verify", "clean;compile")
