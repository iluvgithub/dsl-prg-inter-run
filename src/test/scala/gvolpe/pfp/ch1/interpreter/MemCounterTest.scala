package gvolpe.pfp.ch1.interpreter

import cats.Monad
import cats.effect.IO
import cats.implicits.*
import gvolpe.pfp.ch1.dsl.Counter
import munit.CatsEffectSuite
import org.scalatest.matchers.should.Matchers.shouldBe

class MemCounterTest extends CatsEffectSuite:

  def program[F[_]: Monad](c: Counter[F]): F[Int] =
    for {
      n <- c.get
      _ <- c.incr
      _ <- c.incr
      y <- c.get
    } yield y

  test("incr and get"):
    // arrange
    val ioCounter: IO[Counter[IO]] = MemCounter.make[IO]
    // act
    val prg: IO[Int] = ioCounter.flatMap(program)
    // assert
    prg.map(_ shouldBe 2)

  test("incr, replicate and get"):
    // arrange
    val ioCounter: IO[Counter[IO]] = MemCounter.make[IO]
    // act
    val prg: IO[Int] = for {
      c <- ioCounter
      _ <- c.incr
      n <- c.get
      _ <- c.incr.replicateA(5).void
      y <- c.get
    } yield y
    // assert
    prg.map(_ shouldBe 6)
