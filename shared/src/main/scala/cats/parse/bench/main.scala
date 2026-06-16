package cats.parse.bench

import _root_.bench.*

import scala.collection.mutable

private val benchmarks: Seq[(String, () => Any)] = Seq(
  ("JSON Benchmark", () => hotJson.parse(GeneratedInputsJson.input).toOption.get),
  ("Lua Benchmark", () => lua.ParsleyLua.parse(GeneratedInputsLua.input).toOption.get),
)
private val warmupIterations = 5
private val measurementIterations = 5
private val iterationTime = 10000L

@main def main(): Unit = {
  for ((name, benchmark) <- benchmarks) {
    println(s"\nRunning $name...")
    runWarmup(benchmark)
    val results = runMeasurement(benchmark)
    printResults(results)
  }
}

private def runBenchmarkIteration(benchmark: () => Any): Double = {
  val start = System.currentTimeMillis()
  var count = 0L
  while (System.currentTimeMillis() - start < iterationTime) {
    benchmark()
    count += 1
  }
  val end = System.currentTimeMillis()
  (end - start).toDouble / count
}

private def runWarmup(benchmark: () => Any): Unit = {
  println("Starting warmup...")
  for (i <- 1 to warmupIterations) {
    val time = runBenchmarkIteration(benchmark)
    println(s"Warmup $i: $time ms/op")
  }
}

private def runMeasurement(benchmark: () => Any): mutable.ArrayBuffer[Double] = {
  println("\nStarting measurement...")
  val results = mutable.ArrayBuffer[Double]()
  for (i <- 1 to measurementIterations) {
    val count = runBenchmarkIteration(benchmark)
    results += count
    println(s"Iteration $i: $count ms/op")
  }
  results
}

private def printResults(results: mutable.ArrayBuffer[Double]): Unit = {
  val n = results.size
  val mean = results.sum / n
  val variance = results.map(x => (x - mean) * (x - mean)).sum / (n - 1)
  val stddev = math.sqrt(variance)
  val stderr = stddev / math.sqrt(n)
  val tValue = tDistribution99_9(n - 1)
  val ci = tValue * stderr
  val min = results.min
  val max = results.max

  println(s"\nResults:")
  println(f"Mean: $mean%.3f ±(99.9%%) $ci%.3f ms/op")
  println(f"Std Dev: $stddev%.3f ms/op")
  println(f"Min: $min%.3f ms/op, Max: $max%.3f ms/op")
}

// Critical values of the t-distribution for 99.9% confidence (two-tailed, α = 0.001)
private def tDistribution99_9(df: Int): Double = {
  // Pre-computed t-values for common degrees of freedom (df = 1..30), matching JMH behaviour
  val table = Array(
    636.619, // df=1
    31.599,  // df=2
    12.924,  // df=3
    8.610,   // df=4
    6.869,   // df=5
    5.959,   // df=6
    5.408,   // df=7
    5.041,   // df=8
    4.781,   // df=9
    4.587,   // df=10
    4.437,   // df=11
    4.318,   // df=12
    4.221,   // df=13
    4.140,   // df=14
    4.073,   // df=15
    4.015,   // df=16
    3.965,   // df=17
    3.922,   // df=18
    3.883,   // df=19
    3.850,   // df=20
    3.819,   // df=21
    3.792,   // df=22
    3.768,   // df=23
    3.745,   // df=24
    3.725,   // df=25
    3.707,   // df=26
    3.690,   // df=27
    3.674,   // df=28
    3.659,   // df=29
    3.646    // df=30
  )
  if (df >= 1 && df <= 30) table(df - 1)
  else if (df > 30) 3.291 // approximation for large df (z-value for 99.9%)
  else 636.619 // fallback
}

private val hotJson = json.ParsleyJson.json

private def parsleyBench(): Any = {

}