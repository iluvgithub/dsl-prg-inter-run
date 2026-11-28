package gvolpe.pfp.ch1.interpreter

import munit.FunSuite
import cats.effect.IO
import gvolpe.pfp.ch1.dsl.Counter

class MemCounterTest extends FunSuite:

  test("incr and get"):
    // arrange
    val c: IO[Counter[IO]] = MemCounter.make[IO]
    // act

    // assert
