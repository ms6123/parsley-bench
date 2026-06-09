package cats.parse.bench

import cats.parse.bench.json.{Ugh10kBench, Ugh10kErrorBench}
import cats.parse.bench.lua.{LuaWoWBench, LuaWoWErrorBench}
import org.openjdk.jmh.annotations.*

import java.util.concurrent.TimeUnit

private val jsonBench = new Ugh10kBench()
private val luaBench = new LuaWoWBench()

@State(Scope.Benchmark)
@Warmup(iterations = 5, time = 3)
@Measurement(iterations = 10, time = 3)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
class ParsleyBench {
//  @Benchmark
//  @Fork(value = 2, jvmArgsAppend = Array("-Dparsley.jit.enabled=false"))
//  def jsonInterpreter(): Any = {
//    jsonBench.parsleyParseHot()
//  }

  @Benchmark
  @Fork(value = 2, jvmArgsAppend = Array("-Dparsley.jit.enabled=true"))
  def jsonJit(): Any = {
    jsonBench.parsleyParseHot()
  }

//  @Benchmark
//  @Fork(value = 2, jvmArgsAppend = Array("-Dparsley.jit.enabled=false"))
//  def luaInterpreter(): Any = {
//    luaBench.parsleyParseHot()
//  }

  @Benchmark
  @Fork(value = 2, jvmArgsAppend = Array("-Dparsley.jit.enabled=true"))
  def luaJit(): Any = {
    luaBench.parsleyParseHot()
  }
}
