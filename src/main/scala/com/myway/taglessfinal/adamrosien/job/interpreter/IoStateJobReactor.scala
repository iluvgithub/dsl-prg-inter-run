package com.myway.taglessfinal.adamrosien.job.interpreter

import cats.data.Chain
import cats.effect.{ IO, Outcome, Ref }
import com.myway.taglessfinal.adamrosien.job.dsl.*
import com.myway.taglessfinal.adamrosien.job.program.NextJobStarter

object IoStateJobReactor:

  def reactor[C[_], M[_, _]](
    jobFactory: JobFactory[IO],
    stateRef: Ref[IO, StateJob[Chain, IO, Map]],
  ): Reactor[IO] = new Reactor[IO] {
    override def whenAwake(
      onStart: JobId => IO[Unit],
      onComplete: (JobId, Outcome[IO, Throwable, Unit]) => IO[Unit],
    ): IO[Unit] =
      NextJobStarter(jobFactory, stateRef, onStart, onComplete).startNextJob
        .iterateUntil(_.isEmpty)
        .void
  }
