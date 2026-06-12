package cats.parse.bench.lua

val fileNames = List(
  "simple.lua",
//  "compile.lua",
//  "pickers.lua",
//  "prototypes.lua",
)

@main def testLuaParser(): Unit = {
  val texts = fileNames.map(fileName => scala.io.Source.fromFile(s"/Users/llama/Documents/Imperial/Year3/FYP/benchmarks/src/main/resources/$fileName").mkString)
  for ((fileName, text) <- fileNames.zip(texts)) {
    val result = ParsleyLua.parse(text)
    result match {
      case Right(ast) => println(s"$fileName: SUCCESS (parsed ${text.length} chars)")
      case Left(err) => println(s"$fileName: FAILED: ${err.toString.take(300)}")
    }
    val fpResult = fastparse.parse(text)
    println(s"Results match: ${fpResult == result}")
  }

  while (true) {
    for (text <- texts) {
      ParsleyLua.parseCold(text).toOption.get
    }
  }
}
