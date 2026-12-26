package com.myway.taglessfinal.adamrosien.job.program
import cats.syntax.all.*

import cats.Monad
import cats.effect.Ref
import com.myway.taglessfinal.adamrosien.job.dsl.{ JobFactory, JobId, JobScheduler, StateJob }

object StateJobScheduler:
  def scheduler[C[_], F[_]: Monad, M[_, _]](
    jobFactory: JobFactory[F],
    stateRef: Ref[F, StateJob[C, F, M]],
  ): JobScheduler[F] = new JobScheduler[F] {
    override def schedule[A](task: F[A]): F[JobId] =
      for
        job <- jobFactory.create(task)
        _   <- stateRef.update(_.enqueue(job))
      yield job.id
  }
