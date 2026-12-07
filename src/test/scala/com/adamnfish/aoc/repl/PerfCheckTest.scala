package com.adamnfish.aoc.repl

import com.adamnfish.aoc.repl.PerfCheck
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.*

class PerfCheckTest extends AnyFreeSpec with Matchers:
  "keepGoing" - {
    "runs at least the minimum number of times, even over budget" in {
      PerfCheck.keepGoing(PerfCheck.minRuns - 1, 1.hour) shouldBe true
    }

    "keeps going within the budget" in {
      PerfCheck.keepGoing(PerfCheck.minRuns, 1.second) shouldBe true
    }

    "stops once the budget is spent" in {
      PerfCheck.keepGoing(PerfCheck.minRuns, PerfCheck.budget) shouldBe false
    }

    "stops at the maximum number of runs" in {
      PerfCheck.keepGoing(PerfCheck.maxRuns, Duration.Zero) shouldBe false
    }
  }

  "stats" - {
    "calculates the mean, median and range" in {
      val stats = PerfCheck.stats(Vector(1, 2, 3, 10).map(_.millis))
      stats.mean shouldBe 4.millis
      stats.median shouldBe 2500.micros
      stats.min shouldBe 1.millis
      stats.max shouldBe 10.millis
    }

    "calculates the sample standard deviation" in {
      val stats = PerfCheck.stats(Vector(2, 4, 4, 4, 5, 5, 7, 9).map(_.millis))
      // sample variance is 32 / 7
      stats.stdDev.toNanos shouldBe math.round(math.sqrt(32.0 / 7) * 1e6)
    }
  }

  "summarise" - {
    "leaves the warm-up runs out of the stats" in {
      val summary =
        PerfCheck.summarise(Vector(100, 50, 20, 10, 10, 10).map(_.millis))
      summary.warmup shouldBe 3
      summary.measured shouldBe 3
      summary.settled.mean shouldBe 10.millis
      summary.speedup shouldBe 10.0
      summary.settledDown shouldBe true
    }

    "notices when the settled runs are still getting faster" in {
      val summary =
        PerfCheck.summarise(
          Vector(100, 90, 80, 70, 40, 20, 10, 5).map(_.millis)
        )
      summary.drift should be < 0.0
      summary.settledDown shouldBe false
    }
  }

  "sparkLevels" - {
    "spans the levels on a log scale" in {
      PerfCheck.sparkLevels(Vector(1000, 100, 10, 1).map(_.millis), 4) shouldBe
        Vector(3, 2, 1, 0)
    }

    "is flat when every run takes the same time" in {
      PerfCheck.sparkLevels(Vector(5, 5, 5).map(_.millis), 8) shouldBe
        Vector(0, 0, 0)
    }
  }

  "sparkColumns" - {
    "leaves short series alone" in {
      val times = Vector(3, 1, 2).map(_.millis)
      PerfCheck.sparkColumns(times, 5) shouldBe times
    }

    "takes the median of each group of runs" in {
      PerfCheck.sparkColumns(
        Vector(9, 1, 2, 4, 5, 6).map(_.millis),
        2
      ) shouldBe Vector(2.millis, 5.millis)
    }
  }

  "warmupColumns" - {
    "gives the earliest runs a column each and groups later runs" in {
      val times = Vector.tabulate(100)(i => (100 - i).millis)
      val columns = PerfCheck.warmupColumns(times, 10)
      columns.take(2) shouldBe Vector(100.millis, 99.millis)
      columns.last should be < 20.millis
      columns.size should be <= 10
    }
  }
