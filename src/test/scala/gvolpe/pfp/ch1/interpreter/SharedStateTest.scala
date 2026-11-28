package gvolpe.pfp.ch1.interpreter

import cats.data.State
import munit.FunSuite
import org.scalatest.matchers.should.Matchers.shouldBe
class SharedStateTest  extends FunSuite:

  test("modify"):
    println()