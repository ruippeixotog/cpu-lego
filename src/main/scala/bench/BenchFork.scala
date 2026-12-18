package bench

/** Entry point for a single benchmark fork, launched by [[Bench]] with the same `java` and classpath but G1: it warms
  * the workload up for a fixed time, measures for a fixed time, and prints one result line for the parent to parse.
  * Nothing else may print to stdout — the parent reads only the result line.
  */
object BenchFork {

  val resultPrefix = "BENCH_FORK_RESULT"

  def main(args: Array[String]): Unit = {
    val name :: warmup :: measureSeconds :: flags = args.toList: @unchecked
    val measurement =
      measure(Workloads.named(name).get, warmup.toDouble, measureSeconds.toDouble, flags.contains("--profile"))
    println(formatResult(measurement))
  }

  /** Warm up for `warmupSeconds`, then measure for `measureSeconds` (at least one iteration) and report the median
    * ns/edge across measured iterations. In `--profile` mode the transition watch is installed after warmup, so only
    * measured iterations are counted.
    */
  def measure(
      workload: Workload,
      warmupSeconds: Double,
      measureSeconds: Double,
      profile: Boolean = false,
      engineFactory: Workload.EngineFactory = Bench.gateEngineFactory
  ): ForkMeasurement = {
    val run = workload.build(engineFactory)

    val warmT0 = System.nanoTime()
    while ((System.nanoTime() - warmT0).toDouble < warmupSeconds * 1e9) run.iterate()

    val countTransitions =
      if (profile) {
        var count = 0L
        run.ports.foreach(port => run.engine.watch(port)(_ => count += 1))
        () => count
      } else () => 0L

    val samples = scala.collection.mutable.ArrayBuffer.empty[Double]
    var totalEdges = 0L
    var iters = 0
    val t0 = System.nanoTime()
    while (iters == 0 || (System.nanoTime() - t0).toDouble < measureSeconds * 1e9) {
      val it0 = System.nanoTime()
      val edges = run.iterate()
      val durNs = System.nanoTime() - it0
      require(edges > 0, s"benchmark iteration for '${workload.name}' drove no clock edges")
      samples += durNs.toDouble / edges
      totalEdges += edges
      iters += 1
    }
    val transitions = countTransitions()
    ForkMeasurement(Bench.median(samples.toSeq), transitions.toDouble / totalEdges)
  }

  def formatResult(m: ForkMeasurement): String =
    s"$resultPrefix ${m.medianNsPerEdge} ${m.transitionsPerEdge}"

  def parseResult(line: String): ForkMeasurement = {
    val parts = line.split("\\s+")
    require(
      parts.length == 3 && parts(0) == resultPrefix,
      s"malformed benchmark fork result line: '$line'"
    )
    ForkMeasurement(parts(1).toDouble, parts(2).toDouble)
  }

}
