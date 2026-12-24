package com.myway.scalawithcats.crdt

import munit.FunSuite
import org.scalatest.matchers.should.Matchers.*

class GCounterTest extends FunSuite:

  given BoundedSemiLattice[Int] with
    def empty: Int                   = Int.MinValue
    def combine(x: Int, y: Int): Int = x.max(y)

  test("increment combines the amount with the selected machine counter"):
    val counter = Map("machine-1" -> 2)

    val updated = GCounter[Map, String, Int].increment(counter)("machine-1", 3)

    updated shouldBe Map("machine-1" -> 3)

  test("increment initializes a machine that has no counter yet"):
    val counter = Map("machine-1" -> 2)

    val updated = GCounter[Map, String, Int].increment(counter)("machine-2", 4)

    updated shouldBe Map("machine-1" -> 2, "machine-2" -> 4)

  test("merge combines counters from both replicas"):
    val left  = Map("machine-1" -> 2, "machine-2" -> 5)
    val right = Map("machine-1" -> 3, "machine-3" -> 7)

    val merged = GCounter[Map, String, Int].merge(left, right)

    merged shouldBe Map("machine-1" -> 3, "machine-2" -> 5, "machine-3" -> 7)

  test("total combines all machine counters"):
    val counter = Map("machine-1" -> 2, "machine-2" -> 5, "machine-3" -> 7)

    GCounter[Map, String, Int].total(counter) shouldBe 7

  test("an empty counter has the monoid identity total"):
    GCounter[Map, String, Int].total(Map.empty) shouldBe Int.MinValue

  test("counter operations work with another bounded semilattice"):
    given BoundedSemiLattice[Long] with
      def empty: Long                     = Long.MinValue
      def combine(x: Long, y: Long): Long = x.max(y)

    val left  = Map("machine-1" -> 1L)
    val right = Map("machine-1" -> 2L, "machine-2" -> 3L)

    val updated = GCounter[Map, String, Long].increment(left)("machine-2", 4L)
    val merged  = GCounter[Map, String, Long].merge(updated, right)

    merged shouldBe Map("machine-1" -> 2L, "machine-2" -> 4L)

    GCounter[Map, String, Long].total(right) shouldBe 3L
