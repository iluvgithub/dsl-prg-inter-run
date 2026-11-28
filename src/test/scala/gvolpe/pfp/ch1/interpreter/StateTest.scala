package gvolpe.pfp.ch1.interpreter

import cats.data.State
import munit.FunSuite
import org.scalatest.matchers.should.Matchers.shouldBe

class StateTest extends FunSuite:

  test("modify"):
    // arrange
    val nextInt: State[Int, Int] =
      State(s      => (s + 1, s * 2))

    def seq: State[Int, Int] =
      for {
        n1 <- nextInt
        n2 <- nextInt
        n3 <- nextInt
      } yield n1 + n2 + n3

    // act
    val out: (Int, Int) = seq.run(0).value
    // assert
    out shouldBe (3, 6)