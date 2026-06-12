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

package cats.parse.bench.json

import cats.parse.bench.utils.toEither
import fastparse.Parsed
import org.openjdk.jmh.annotations.*
import org.parboiled2.ParseError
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
private[json] abstract class JmhBenchmarks(name: String, shouldSucceed: Boolean) {
  val text: String =
    Source.fromResource(name, getClass.getClassLoader).getLines().mkString("\n")

  @Benchmark
  def catsParseParse(): Any =
    pickEither(Json.parser.parse(text).left.map(_.toString()).map(_._2))

  @Benchmark
  def fastparseParse(): Any =
    pickEither(_root_.fastparse.parse(text, JsonParse.jsonExpr(using _)).toEither)

  @Benchmark
  def parboiled2Parse(): Any = {
    val parser = new JsonParser(text)
    pickEither(parser.Json.run() match {
      case scala.util.Success(ast) => Right(ast)
      case scala.util.Failure(e: ParseError) => Left(parser.formatError(e))
      case scala.util.Failure(e) => Left(e.getMessage)
    })
  }

  @Benchmark
  def parsleyParseCold(): Any =
    pickEither((~hotParsley).parse(text).toEither)

  // Stable instance to warm up
  val hotParsley = ParsleyJson.json

  @Benchmark
  def parsleyParseHot(): Any =
    pickEither(hotParsley.parse(text).toEither)

  val hotOldParsley = ParsleyJsonOld.json

  @Benchmark
  @Fork(jvmArgsAppend = Array("-Dparsley.jit.unsafe=true"))
  def parsleyParseUnsafe(): Any =
    pickEither(hotParsley.parse(text).toEither)

  @Benchmark
  @Fork(jvmArgsAppend = Array("-Dparsley.jit.enabled=false"))
  def parsleyInterpreter(): Any =
    pickEither(hotParsley.parse(text).toEither)

  @Benchmark
  def parsleyParseOld(): Any =
    pickEither(org.http4s.parsley.runParserThreadSafe(hotOldParsley, text).toEither)

  private def pickEither(either: Either[String, JValue]): Any = 
    if (shouldSucceed) either.toOption.get else either.swap.toOption.get
}

class CountriesBench extends JmhBenchmarks("countries.geo.json", true)
class Ugh10kBench extends JmhBenchmarks("ugh10k.json", true)
class Ugh10kErrorBench extends JmhBenchmarks("ugh10k_error.json", false)
