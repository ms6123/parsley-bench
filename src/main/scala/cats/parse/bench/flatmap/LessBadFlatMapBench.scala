package cats.parse.bench.flatmap

import cats.parse.bench.flatmap.LessBadFlatMapBench.*
import org.openjdk.jmh.annotations.*

import java.util.concurrent.TimeUnit
import scala.util.Random

@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@Fork(5)
@Warmup(iterations = 5, time = 10)
@Measurement(iterations = 5, time = 10)
class LessBadFlatMapBench {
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

object LessBadFlatMapBench {
  private object Cats {
    import _root_.cats.parse.Numbers.digit
    import _root_.cats.parse.Parser as P

    val parser: P[Unit] = P.caret.with1.flatMap(it => if (it.offset < 0) ??? else digit).rep.void *> P.end
  }

  private object Parsley {
    import _root_.parsley.quick.*

    val parser: Parsley[Unit] = many(offset.flatMap(it => if (it < 0) ??? else digit)) ~> eof
  }

  private object FastParse {
    import _root_.fastparse.*
    import _root_.fastparse.Parsed.*

    // Doesn't make much difference
    private def digit[$: P]: P[Char] = CharPred(_.isDigit).!.map(_.head)

    def parser[$: P]: P[Unit] = P(
      Index.flatMapX { offset =>
        if (offset < 0) ???
        else digit
      }.repX.map(_ => ()) ~~ End
    )
  }
}
