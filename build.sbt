import Dependencies.*
import sbtcrossproject.CrossPlugin.autoImport.*

val scala3 = "3.8.3"

ThisBuild / tlBaseVersion := "1.1"
ThisBuild / scalaVersion := scala3

lazy val bench = crossProject(JVMPlatform, JSPlatform, NativePlatform)
  .crossType(CrossType.Full)
  .in(file("."))
  .enablePlugins(NoPublishPlugin)
  .settings(
    resolvers += Resolver.mavenLocal,
    name := "bench",
    coverageEnabled := false,
    scalacOptions ++= Seq("-Wconf:cat=unused-nowarn:s", "-nowarn"),
    libraryDependencies ++=
        Seq(
          catsParse.value,
          fastParse.value,
          parsley.value,
        ),
    Compile / sourceGenerators ++= Seq(
      Tasks.customSourceGenerator("lua", "prototypes.lua").taskValue,
      Tasks.customSourceGenerator("json", "ugh10k.json").taskValue,
    ),
  )
  .jvmSettings(
    scalacOptions ++= Seq("-java-output-version", "17"),
    libraryDependencies ++= Seq(
//      jawnAst.value,
      parboiled.value,
    ),
    jsJvmSettings,
  )
  .jvmConfigure(_.enablePlugins(JmhPlugin))
  .jsSettings(
    libraryDependencies += parboiled.value,
    jsJvmSettings,
    scalaJSUseMainModuleInitializer := true,
    scalaJSStage := FullOptStage,
  )

bench.native / nativeConfig ~= {
  _.withMode(scala.scalanative.build.Mode.release)
}

lazy val root = project.in(file("root-project"))
  .enablePlugins(NoPublishPlugin)
  .aggregate(bench.jvm, bench.js, bench.native)

ThisBuild / dependencyOverrides += parsley.value

lazy val jsJvmSettings = Seq(
  Compile / unmanagedSourceDirectories +=
      crossProjectBaseDirectory.value / "js-jvm" / "src" / "main" / "scala",

  Test / unmanagedSourceDirectories +=
      crossProjectBaseDirectory.value / "js-jvm" / "src" / "test" / "scala"
)