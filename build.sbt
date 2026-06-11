import Dependencies.*

val scala3 = "3.8.3"

ThisBuild / tlBaseVersion := "1.1"
ThisBuild / scalaVersion := scala3

lazy val root = project.in(file("."))
  .enablePlugins(JmhPlugin, NoPublishPlugin)
  .settings(
    resolvers += Resolver.mavenLocal,
    name := "bench",
    coverageEnabled := false,
    scalacOptions ++= Seq("-Wconf:cat=unused-nowarn:s", "-java-output-version", "17", "-nowarn"),
    libraryDependencies ++=
        Seq(
          catsParse,
          fastParse,
          parsley,
          parsleyCats,
          jawnAst.value,
          parboiled,
          attoCore,
          parsleyOld,
        )
  )

ThisBuild / dependencyOverrides += parsley