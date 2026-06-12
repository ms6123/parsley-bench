package cats.parse.bench

import cats.parse.bench.json.{CountriesBench, Ugh10kBench, Ugh10kErrorBench}
import cats.parse.bench.lua.{LuaSimpleBench, LuaWoWBench, LuaWoWErrorBench}
import org.openjdk.jmh.annotations.*

import java.util.concurrent.TimeUnit

private[bench] val smallJsonBench = new CountriesBench()
private[bench] val smallLuaBench = new LuaSimpleBench()
private[bench] val bigJsonBench = new Ugh10kBench()
private[bench] val bigLuaBench = new LuaWoWBench()

@State(Scope.Benchmark)
@Warmup(iterations = 5, time = 3)
@Measurement(iterations = 10, time = 3)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Fork(value = 2, jvmArgsAppend = Array("-Dparsley.jit.unsafe=true"))
class ParsleyUnsafeBench {
  @Benchmark
  def jsonSmall(): Any = {
    smallJsonBench.parsleyParseHot()
  }

  @Benchmark
  def jsonBig(): Any = {
    bigJsonBench.parsleyParseHot()
  }

  @Benchmark
  def luaSmall(): Any = {
    smallLuaBench.parsleyParseHot()
  }

  @Benchmark
  def luaBig(): Any = {
    bigLuaBench.parsleyParseHot()
  }
}
