package gvolpe.pfp.ch1.interpreter

import munit.FunSuite
import cats.effect.IO
import gvolpe.pfp.ch1.dsl.Counter
import org.scalatest.matchers.should.Matchers.shouldBe
import munit.CatsEffectSuite

class MemCounterTest extends CatsEffectSuite:

  test("incr and get"):
    // arrange
    val ioCounter: IO[Counter[IO]] = MemCounter.make[IO]
    // act
    val prg: IO[Int] = for {
      c <- ioCounter
      n <- c.get
      _ <- c.incr
      _ <- c.incr
      y <- c.get
    } yield y
    // assert
    prg.map(_ shouldBe 2)
