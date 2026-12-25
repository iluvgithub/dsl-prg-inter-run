package com.myway.taglessfinal.adamrosien.job.interpreter
import cats.effect.kernel.Deferred
import cats.effect.{ IO, OutcomeIO }
import com.myway.taglessfinal.adamrosien.job.dsl.*

import java.util.UUID

object ApplicativeJobFactory:

  def apply(): JobFactory[IO] = new JobFactory[IO] {

    override def create[A](task: IO[A]): IO[Scheduled[IO]] =
      IO.pure(JobId(UUID.randomUUID())). //
      map(Scheduled(_, task.map(_ => ())))

    override def start(scheduled: Scheduled[IO]): IO[Running[IO]] =
      for
        exitCase <- Deferred[IO, OutcomeIO[Unit]]
        fiber    <- scheduled.task.void.guaranteeCase(out => exitCase.complete(out).void).start
      yield Running(scheduled.id, fiber, exitCase)

    override def await(running: Running[IO]): IO[Completed[IO]] =
      running.exitCase.get.map(Completed(running.id, _))
  }
