package alacarte.claude.calc

import alacarte.claude.util.{*, given}
import munit.FunSuite
import org.scalatest.matchers.should.Matchers.*

class ValAddMultTest extends FunSuite:

  given Field[Long] with
    def fromA(n: Long): Long = n

    def add(x: Long, y: Long): Long = x + y

    def mul(x: Long, y: Long): Long = x * y

  test("mass fold"):
    // arrange
    val n = 50//000
    val a = ""

    type ValLong[X] = Val[Long, X]
    val x0: Fix[ValLong :+: Add] = fromValue(0L)
    val y: Fix[ValLong :+: Add] = (1 to n).foldLeft(x0)(
      (acc, i) => add(acc, fromValue(i + 0L))
    )
    // act
    val out: Long = eval[Long, ValLong :+: Add](y)
    // assert
    out shouldBe 1L * n * (n + 1) / 2L

