import sbt.Keys.{resourceDirectory, sourceManaged}
import sbt.librarymanagement.Configuration
import sbt.{Compile, Def, IO, sbtSlashSyntaxRichConfiguration}
import sbt.io.RichFile

import java.io.File

object Tasks {
  def customSourceGenerator(name: String, path: String) = Def.task {
    val input = new File(s"src/main/resources/$path")
    val output = new File((Compile / sourceManaged).value, s"bench/GeneratedInputs${name.capitalize}.scala")

    val text = IO.read(input)

    def escape(s: String): String =
      s.flatMap {
        case '\\' => "\\\\"
        case '"' => "\\\""
        case '\n' => "\\n"
        case '\r' => "\\r"
        case '\t' => "\\t"
        case c => c.toString
      }

    // Keep well below 65535 because the limit is bytes, not chars.
    val chunks = text.grouped(16000).map(escape).toVector

    val chunkLiterals =
      chunks.map(ch => s""""$ch"""").mkString(",\n      ")

    IO.write(
      output,
      s"""
         |package bench
         |
         |object GeneratedInputs${name.capitalize} {
         |  val input: String =
         |    Array(
         |      $chunkLiterals
         |    ).mkString
         |}
         |""".stripMargin
    )

    Seq(output)
  }
}