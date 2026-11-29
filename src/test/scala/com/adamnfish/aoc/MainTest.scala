package com.adamnfish.aoc

import cats.effect.IO
import cats.effect.testing.scalatest.AsyncIOSpec
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

class MainTest extends AsyncFreeSpec with AsyncIOSpec with Matchers:
  "the test setup works" in {
    IO.pure(1 + 1).asserting(_ shouldBe 2)
  }
