import sbt._
import org.portablescala.sbtplatformdeps.PlatformDepsPlugin.autoImport._

object Dependencies {
  lazy val catsParse = Def.setting("org.typelevel" %%% "cats-parse" % "1.1.0")
  lazy val cats = Def.setting("org.typelevel" %%% "cats-core" % "2.13.0")
  lazy val munit = Def.setting("org.scalameta" %%% "munit" % "1.2.4")
  lazy val munitScalacheck = Def.setting("org.scalameta" %%% "munit-scalacheck" % "1.2.0")
  lazy val fastParse = Def.setting("com.lihaoyi" %%% "fastparse" % "3.1.1")
//  lazy val parsley = "org.http4s" %% "parsley" % "1.5.0-M3"
  lazy val parsley = Def.setting("com.github.j-mie6" %%% "parsley" % "6.5.4-SNAPSHOT")
//  lazy val parsleyCats = Def.setting("com.github.j-mie6" %%% "parsley-cats" % "1.5.0")
  lazy val jawnAst = Def.setting("org.typelevel" %% "jawn-ast" % "1.6.0")
  lazy val parboiled = Def.setting("org.parboiled" %%% "parboiled" % "2.5.1")
}
