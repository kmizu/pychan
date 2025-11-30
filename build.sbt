ThisBuild / scalaVersion := "3.3.5"

lazy val root = (project in file("."))
  .settings(
    name := "pychan",
    version := "0.1.0",
    scalacOptions ++= Seq(
      "-deprecation",
      "-feature",
      "-unchecked"
    ),
    libraryDependencies += "org.scalameta" %% "munit" % "1.0.4" % Test,
    testFrameworks += new TestFramework("munit.Framework")
  )
