name := "expressions-algebraic-scala"
version := "0.4"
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
  "io.higherkindness" %% "droste-core"     % "0.10.0",
  "io.chrisdavenport" %% "cats-scalacheck" % "0.3.2"  % Test,
  "org.scalameta" %% "munit-scalacheck" % "1.3.1" % Test,
  "org.typelevel"     %% "cats-laws"       % "2.13.0" % Test
)

enablePlugins(ScraiPlugin)
