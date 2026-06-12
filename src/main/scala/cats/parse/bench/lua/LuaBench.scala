/*
 * Copyright (c) 2021 Typelevel
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of
 * this software and associated documentation files (the "Software"), to deal in
 * the Software without restriction, including without limitation the rights to
 * use, copy, modify, merge, publish, distribute, sublicense, and/or sell copies of
 * the Software, and to permit persons to whom the Software is furnished to do so,
 * subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all
 * copies or substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS
 * FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR
 * COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER
 * IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN
 * CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package cats.parse.bench.lua

import org.openjdk.jmh.annotations.*
import org.typelevel.jawn.ast.JValue

import java.util.concurrent.TimeUnit
import scala.io.Source

/* Based on https://github.com/typelevel/jawn/blob/v1.0.0/benchmark/src/main/scala/jawn/JmhBenchmarks.scala */
@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Fork(5)
@Warmup(iterations = 5, time = 10)
@Measurement(iterations = 5, time = 10)
private[lua] abstract class JmhBenchmarks(name: String, shouldSucceed: Boolean) {
  val text: String =
    Source.fromResource(name, getClass.getClassLoader).getLines().mkString("\n")
  
  @Benchmark
  def catsParseParse(): Any =
    pickEither(cats.parse(text))

  @Benchmark
  def fastparseParse(): Any =
    pickEither(fastparse.parse(text))

  @Benchmark
  def parboiled2Parse(): Any =
    pickEither(parboiled2.parse(text))

  @Benchmark
  def parsleyParseCold(): Any =
    pickEither(ParsleyLua.parseCold(text))

  @Benchmark
  def parsleyParseHot(): Any =
    pickEither(ParsleyLua.parse(text))

  @Benchmark
  @Fork(jvmArgsAppend = Array("-Dparsley.jit.enabled=false"))
  def parsleyParseInterpreter(): Any =
    pickEither(ParsleyLua.parse(text))

  @Benchmark
  @Fork(jvmArgsAppend = Array("-Dparsley.jit.unsafe=true"))
  def parsleyParseUnsafe(): Any =
    pickEither(ParsleyLua.parse(text))

  private def pickEither(either: Either[String, AST.Chunk]): Any =
    if (shouldSucceed) either.toOption.get else either.swap.toOption.get
}

class LuaSimpleBench extends JmhBenchmarks("simple.lua", true)
class LuaWoWBench extends JmhBenchmarks("prototypes.lua", true)
class LuaWoWErrorBench extends JmhBenchmarks("prototypes_error.lua", false)