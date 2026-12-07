package com.adamnfish.aoc.repl

import scala.concurrent.duration.*

/** A performance check runs a solution repeatedly so that the JIT has time to
  * compile its hot paths, then summarises the run times once they have settled.
  *
  * As with JMH and hyperfine, the early (cold) runs are treated as warm-up and
  * left out of the summary. Runs continue until the time budget is spent,
  * within the minimum and maximum number of runs. The first half of the runs
  * are warm-up.
  */
object PerfCheck:
  val budget: FiniteDuration = 5.seconds
  val minRuns = 6
  val maxRuns = 100_000

  /** How far apart the two halves of the settled runs can be before the run
    * time is treated as still changing.
    */
  val driftTolerance = 0.1

  def keepGoing(runs: Int, elapsed: FiniteDuration): Boolean =
    runs < minRuns || (runs < maxRuns && elapsed < budget)

  def warmupCount(runs: Int): Int = runs / 2

  case class Stats(
      mean: FiniteDuration,
      stdDev: FiniteDuration,
      median: FiniteDuration,
      min: FiniteDuration,
      max: FiniteDuration
  )

  case class Summary(
      times: Vector[FiniteDuration],
      warmup: Int,
      settled: Stats,
      /** Relative change in median between the first and second halves of the
        * settled runs: negative while the solution is still getting faster.
        */
      drift: Double
  ):
    def first: FiniteDuration = times.head
    def measured: Int = times.size - warmup
    def speedup: Double = first.toNanos.toDouble / settled.median.toNanos
    def settledDown: Boolean = math.abs(drift) <= driftTolerance

  /** Expects at least two run times, so that some remain after warm-up. */
  def summarise(times: Vector[FiniteDuration]): Summary =
    val warmup = warmupCount(times.size)
    val settled = times.drop(warmup)
    val (earlier, later) = settled.splitAt(settled.size / 2)
    val drift =
      if earlier.isEmpty then 0.0
      else medianNanos(later) / medianNanos(earlier) - 1
    Summary(times, warmup, stats(settled), drift)

  def stats(times: Vector[FiniteDuration]): Stats =
    val nanos = times.map(_.toNanos.toDouble)
    val mean = meanNanos(times)
    val variance =
      if nanos.size < 2 then 0.0
      else nanos.map(n => math.pow(n - mean, 2)).sum / (nanos.size - 1)
    Stats(
      mean = fromNanos(mean),
      stdDev = fromNanos(math.sqrt(variance)),
      median = fromNanos(medianNanos(times)),
      min = times.min,
      max = times.max
    )

  /** Narrows a series of run times to at most `width` columns for a sparkline,
    * by taking the median of each group of consecutive runs. The groups are the
    * same size.
    */
  def sparkColumns(
      times: Vector[FiniteDuration],
      width: Int
  ): Vector[FiniteDuration] =
    columns(times, (0 to width).map(i => i * times.size / width))

  /** As [[sparkColumns]], but the groups grow geometrically, so the earliest
    * runs (where the JIT is busy) get a column each and later runs share
    * columns. There can be fewer than `width` columns.
    */
  def warmupColumns(
      times: Vector[FiniteDuration],
      width: Int
  ): Vector[FiniteDuration] =
    columns(
      times,
      (0 to width).map(i =>
        math.round(math.pow(times.size + 1, i.toDouble / width)).toInt - 1
      )
    )

  private def columns(
      times: Vector[FiniteDuration],
      edges: Seq[Int]
  ): Vector[FiniteDuration] =
    if times.size <= edges.size - 1 then times
    else
      edges.distinct
        .sliding(2)
        .collect { case Seq(from, until) =>
          fromNanos(medianNanos(times.slice(from, until)))
        }
        .toVector

  /** The height (0 to `levels - 1`) of each run in a sparkline. The scale is
    * logarithmic so that cold runs, which can be many times slower, don't
    * flatten the settled runs.
    */
  def sparkLevels(times: Vector[FiniteDuration], levels: Int): Vector[Int] =
    val logs = times.map(t => math.log(math.max(t.toNanos, 1L).toDouble))
    val low = logs.min
    val range = logs.max - low
    if range == 0 then logs.map(_ => 0)
    else logs.map(l => math.round((l - low) / range * (levels - 1)).toInt)

  private def meanNanos(times: Vector[FiniteDuration]): Double =
    times.map(_.toNanos.toDouble).sum / times.size

  private def medianNanos(times: Vector[FiniteDuration]): Double =
    val sorted = times.map(_.toNanos.toDouble).sorted
    val middle = sorted.size / 2
    if sorted.size % 2 == 1 then sorted(middle)
    else (sorted(middle - 1) + sorted(middle)) / 2

  private def fromNanos(nanos: Double): FiniteDuration =
    math.round(nanos).nanos
