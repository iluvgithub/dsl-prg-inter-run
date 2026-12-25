package com.myway.taglessfinal.adamrosien.interpreter

import cats.effect.{ IO, Ref }
import cats.effect.Outcome
import com.myway.taglessfinal.adamrosien.dsl.JobFactory
import munit.CatsEffectSuite
import org.scalatest.matchers.should.Matchers

class ApplicativeJobFactoryTest extends CatsEffectSuite with Matchers:

  val factory: JobFactory[IO] = ApplicativeJobFactory()

  test("creates, starts, and awaits a job"):
    val expected = 42

    for
      result    <- Ref.of[IO, Option[Int]](None)
      scheduled <- factory.create(result.set(Some(expected)))
      running   <- factory.start(scheduled)
      completed <- factory.await(running)
      observed  <- result.get
    yield
      completed.id shouldBe scheduled.id
      observed shouldBe Some(expected)
      val succeeded = completed.exitCase match
        case Outcome.Succeeded(_) => true
        case _                    => false
      succeeded shouldBe true

  test("creates, starts, and awaits a failed job"):
    val expectedError = new RuntimeException("job failed")

    for
      scheduled <- factory.create(IO.raiseError[Unit](expectedError))
      running   <- factory.start(scheduled)
      completed <- factory.await(running)
    yield
      completed.id shouldBe scheduled.id
      completed.exitCase match
        case Outcome.Errored(error) => error shouldBe expectedError
        case other                  => fail(s"Expected failed completion, got $other")
