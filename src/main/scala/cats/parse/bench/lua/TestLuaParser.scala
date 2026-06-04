package cats.parse.bench.lua

import scala.io.StdIn

@main def testLuaParser(): Unit = {
//  while (true) {
//    println(ParsleyLua.parse(StdIn.readLine()))
//  }
  val text0 = scala.io.Source.fromFile("/Users/llama/Documents/Imperial/Year3/FYP/benchmarks/src/main/resources/simple.lua").mkString
  val result0 = ParsleyLua.parse(text0)
  result0 match {
    case Right(ast) => println(s"simple.lua: SUCCESS (parsed ${text0.length} chars)")
    case Left(err) => println(s"simple.lua: FAILED: ${err.take(300)}")
  }
//  return

  val text = scala.io.Source.fromFile("/Users/llama/Documents/Imperial/Year3/FYP/benchmarks/src/main/resources/compile.lua").mkString
  val result = ParsleyLua.parse(text)
  result match {
    case Right(ast) => println(s"compile.lua: SUCCESS (parsed ${text.length} chars)")
    case Left(err) => println(s"compile.lua: FAILED: ${err.take(300)}")
  }

  val text2 = scala.io.Source.fromFile("/Users/llama/Documents/Imperial/Year3/FYP/benchmarks/src/main/resources/pickers.lua").mkString
  val result2 = ParsleyLua.parse(text2)
  result2 match {
    case Right(ast) => println(s"pickers.lua: SUCCESS (parsed ${text2.length} chars)")
    case Left(err) => println(s"pickers.lua: FAILED: ${err.take(300)}")
  }

  val fpResult = fastparse.parse(text)
  val cpResult = ParsleyLua.parse(text)
  println(s"Results match: ${fpResult == cpResult}")
}
