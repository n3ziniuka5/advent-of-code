Global / onChangedBuildSource := ReloadOnSourceChanges

ThisBuild / version := "0.1.0-SNAPSHOT"

ThisBuild / scalaVersion := "3.10.1"

name := "advent-of-code-2026"

Compile / run / javaOptions += "--sun-misc-unsafe-memory-access=allow"
Test / javaOptions += "--sun-misc-unsafe-memory-access=allow"

scalacOptions ++= List(
  "-encoding",
  "utf8",
  "-deprecation",
  "-feature",
  "-unchecked",
  "-Wunused:all",
  "-Wnonunit-statement",
  "-Wvalue-discard",
  "-experimental"
)

libraryDependencies ++= List(
  "org.scala-lang.modules" %% "scala-collection-contrib"   % "0.4.0",
  "org.scala-lang.modules" %% "scala-parallel-collections" % "1.3.0",
  "dev.zio"                %% "zio-prelude"                % "1.0.0-RC49",
  "com.lihaoyi"            %% "requests"                   % "0.9.3",
  "org.apache.commons"      % "commons-lang3"              % "3.22.0",
  "dev.zio"                %% "zio-test"                   % "2.1.27" % Test,
  "dev.zio"                %% "zio-test-sbt"               % "2.1.27" % Test
)
