package com.myway.taglessfinal.adamrosien.job.interpreter

import cats.data.Chain
import cats.effect.{ IO, Ref }
import com.myway.taglessfinal.adamrosien.job.dsl.Running
import com.myway.taglessfinal.adamrosien.job.program.NextJobStarter
import munit.CatsEffectSuite
import org.mockito.MockitoSugar
import org.mockito.MockitoSugar.{ mock, verify, when }
import org.scalatest.matchers.should.Matchers

class IoStateJobReactorTest extends CatsEffectSuite with Matchers:
  test("whenAwake "):
    val running        = mock[Running[IO]]
    val nextJobStarter = mock[NextJobStarter[Chain, IO, Map]]

    val run: IO[Option[Running[IO]]] =
      for
        calls <- Ref.of[IO, Int](0)
        next = calls.getAndUpdate(_ + 1).flatMap {
          case 0 => IO(Some(running))
          case _ => IO(None)
        }
        result <- next.iterateUntil(_.isEmpty)
      yield result

    when(nextJobStarter.startNextJob).thenReturn(run)

    for
      opt <- IoStateJobReactor.doWhenAwake(nextJobStarter)
    yield {
      verify(nextJobStarter).startNextJob
      opt shouldBe None
    }
