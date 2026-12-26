package com.myway.taglessfinal.adamrosien.job.interpreter

import cats.effect.{ IO, Outcome, Ref }
import com.myway.taglessfinal.adamrosien.job.dsl.*
import com.myway.taglessfinal.adamrosien.job.program.NextJobStarter

object IoStateJobReactor:

  def reactor[C[_], M[_, _]](
    jobFactory: JobFactory[IO],
    stateRef: Ref[IO, StateJob[C, IO, M]],
  ): Reactor[IO] = new Reactor[IO]:
    override def whenAwake(
      onStart: JobId => IO[Unit],
      onComplete: (JobId, Outcome[IO, Throwable, Unit]) => IO[Unit],
    ): IO[Unit] =
      doWhenAwake(NextJobStarter[C, IO, M](jobFactory, stateRef, onStart, onComplete)).void

  def doWhenAwake[C[_], M[_, _]](nextJobStarter: NextJobStarter[C, IO, M])
    : IO[Option[Running[IO]]] =
    nextJobStarter.startNextJob.iterateUntil(_.isEmpty)
