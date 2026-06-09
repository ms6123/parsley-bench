package cats.parse.bench

import cats.parse.bench.json.{Ugh10kBench, Ugh10kErrorBench}
import cats.parse.bench.lua.LuaWoWErrorBench
import org.openjdk.jmh.annotations.*

import java.util.concurrent.TimeUnit

private val jsonErrorBench = new Ugh10kErrorBench()
private val luaErrorBench = new LuaWoWErrorBench()

@State(Scope.Benchmark)
@Warmup(iterations = 5, time = 3)
@Measurement(iterations = 10, time = 3)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
class ParsleyErrorBench {
//  @Benchmark
//  @Fork(value = 2, jvmArgsAppend = Array("-Dparsley.jit.enabled=false"))
//  def jsonInterpreter(): Any = {
//    jsonBench.parsleyParseHot()
//  }

  @Benchmark
  @Fork(value = 2, jvmArgsAppend = Array("-Dparsley.jit.enabled=true"))
  def jsonJit(): Any = {
    jsonErrorBench.parsleyParseHot()
  }

//  @Benchmark
//  @Fork(value = 2, jvmArgsAppend = Array("-Dparsley.jit.enabled=false"))
//  def luaInterpreter(): Any = {
//    luaBench.parsleyParseHot()
//  }

  @Benchmark
  @Fork(value = 2, jvmArgsAppend = Array("-Dparsley.jit.enabled=true"))
  def luaJit(): Any = {
    luaErrorBench.parsleyParseHot()
  }
}
