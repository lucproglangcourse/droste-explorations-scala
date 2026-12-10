name := "droste-explorations-scala"
version := "0.2"
scalaVersion := "3.9.0"

scalacOptions ++= Seq(
  "-deprecation",
  "-feature",
  "-unchecked",
  "-language:strictEquality",
  "-Wunused:all",
  "-Wvalue-discard",
  "-Wnonunit-statement",
  "-Yexplicit-nulls",
  "-Wsafe-init"
) ++ Option.when(sys.env.contains("CI"))("-Werror")

libraryDependencies ++= Seq(
  "io.higherkindness" %% "droste-core" % "0.10.0",
  "org.scalameta" %% "munit-scalacheck" % "1.3.1" % Test
)

// The existing large hylomorphism case needs more stack than the default JVM provides.
Test / fork := true
Test / javaOptions += "-Xss4m"
