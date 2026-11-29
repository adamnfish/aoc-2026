ThisBuild / organization := "com.adamnfish"
ThisBuild / scalaVersion := "3.9.0"

lazy val root = (project in file("."))
  .settings(
    name := "aoc-2026",
    scalacOptions ++= Seq(
      "-deprecation",
      "-feature",
      "-Werror"
    ),
    libraryDependencies ++= Seq(
      "co.fs2" %% "fs2-core" % "3.16.0",
      "co.fs2" %% "fs2-io" % "3.16.0",
      "org.typelevel" %% "cats-effect" % "3.7.1",
      "com.lihaoyi" %% "fastparse" % "3.1.1",
      // test dependencies
      "org.scalatest" %% "scalatest" % "3.2.20" % Test,
      "org.scalacheck" %% "scalacheck" % "1.20.0" % Test,
      "org.scalatestplus" %% "scalacheck-1-20" % "3.2.20.0" % Test,
      "org.typelevel" %% "scalacheck-effect" % "2.1.0" % Test,
      "org.typelevel" %% "cats-effect-testing-scalatest" % "1.8.0" % Test
    )
  )
