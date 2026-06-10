package cats.parse.bench.flatmap

import cats.parse.bench.flatmap.BadFlatMapBench.*
import org.openjdk.jmh.annotations.{Benchmark, BenchmarkMode, Fork, Measurement, Mode, OutputTimeUnit, Scope, State, Warmup}

import java.util.concurrent.TimeUnit
import scala.util.Random

private val largeNumber = {
  val builder = new StringBuilder
  for (i <- 0 until 10000) {
    builder.append(Random.nextInt(10))
  }
  builder.toString()
}

@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Fork(3)
@Warmup(iterations = 5, time = 3)
@Measurement(iterations = 10, time = 3)
class BadFlatMapBench {
  @Benchmark
  def catsParseParse(): Any =
    Cats.parser.parse(largeNumber).toOption.get

  @Benchmark
  def fastparseParse(): Any =
    fastparse.parse(largeNumber, FastParse.parser(using _)).get

//  @Benchmark
//  def parboiled2Parse(): Any =
//    new Parboiled2(largeNumber).parser.run().get

  @Benchmark
  @Fork(jvmArgsAppend = Array("-Dparsley.jit.enabled=true"))
  def parsleyJit(): Any =
    Parsley.parser.parse(largeNumber).get

  @Benchmark
  @Fork(jvmArgsAppend = Array("-Dparsley.jit.enabled=false"))
  def parsleyInterpreter(): Any =
    Parsley.parser.parse(largeNumber).get
}

object BadFlatMapBench {
  private object Cats {
    import _root_.cats.parse.Parser as P
    import _root_.cats.parse.Numbers.digit

    val parser: P[Unit] = P.caret.with1.flatMap(it => if (it.offset < 0) ??? else P.charIn('0' to '9')).rep.void *> P.end
  }

  private object Parsley {
    import _root_.parsley.quick.*

    val parser: Parsley[Unit] = many(offset.flatMap(it => if (it < 0) ??? else satisfy(_.isDigit))) ~> eof
  }

  private object FastParse {
    import _root_.fastparse.*
    import _root_.fastparse.Parsed._

    def parser[$: P]: P[Unit] = P(
      Index.flatMapX { offset =>
        if (offset < 0) ???
        else CharPred(_.isDigit).!.map(_.head)
      }.repX.map(_ => ()) ~~ End
    )
  }
}

/*@main*/
def main(): Unit = {
  while (true) {
    new BadFlatMapBench().catsParseParse()
  }
}
