package cats.parse.bench.lua

@main def testLuaParser(): Unit = {
  val text = scala.io.Source.fromFile("/Users/llama/Documents/Imperial/Year3/FYP/benchmarks/src/main/resources/compile.lua").mkString
  val result = cats.parse(text)
  result match {
    case Right(ast) => println(s"compile.lua: SUCCESS (parsed ${text.length} chars)")
    case Left(err) => println(s"compile.lua: FAILED: ${err.toString.take(300)}")
  }

  val text2 = scala.io.Source.fromFile("/Users/llama/Documents/Imperial/Year3/FYP/benchmarks/src/main/resources/pickers.lua").mkString
  val result2 = cats.parse(text2)
  result2 match {
    case Right(ast) => println(s"pickers.lua: SUCCESS (parsed ${text2.length} chars)")
    case Left(err) => println(s"pickers.lua: FAILED: ${err.toString.take(300)}")
  }

  val fpResult = fastparse.parse(text)
  val cpResult = cats.parse(text)
  println(s"Results match: ${fpResult == cpResult}")
}
