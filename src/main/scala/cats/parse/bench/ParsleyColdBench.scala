package cats.parse.bench

import cats.parse.bench.json.{CountriesBench, Ugh10kBench, Ugh10kErrorBench}
import cats.parse.bench.lua.{LuaSimpleBench, LuaWoWBench, LuaWoWErrorBench}
import org.openjdk.jmh.annotations.*

import java.util.concurrent.TimeUnit

@State(Scope.Benchmark)
@Warmup(iterations = 5, time = 3)
@Measurement(iterations = 10, time = 3)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Fork(2)
class ParsleyColdBench {
  @Benchmark
  def jsonSmall(): Any = {
    smallJsonBench.parsleyParseCold()
  }

  @Benchmark
  def jsonBig(): Any = {
    bigJsonBench.parsleyParseCold()
  }

  @Benchmark
  def luaSmall(): Any = {
    smallLuaBench.parsleyParseCold()
  }

  @Benchmark
  def luaBig(): Any = {
    bigLuaBench.parsleyParseCold()
  }
}
