package com.myway.taglessfinal.adamrosien.job.program

import cats.Monad
import cats.effect.{ Outcome, Ref }
import cats.syntax.all.*
import com.myway.taglessfinal.adamrosien.job.dsl.*
case class NextJobStarter[C[_], F[_]: Monad, M[_, _]](
  jobFactory: JobFactory[F],
  stateRef: Ref[F, StateJob[C, F, M]],
  onStart: JobId => F[Unit],
  onComplete: (JobId, Outcome[F, Throwable, Unit]) => F[Unit],
  starter:F[Unit]=>F[Unit]
):

  def startNextJob: F[Option[Running[F]]] =
    for
      optJob     <- stateRef.modify(_.dequeue)
      optRunning <- optJob.traverse(startJob)
    yield optRunning

  private def startJob(scheduled: Scheduled[F]): F[Running[F]] =
    for
      runningJob <- jobFactory.start(scheduled)
      _          <- stateRef.update(_.addRunning(runningJob))
      _          <- starter(registerOnComplete(runningJob))
      _          <- onStart(runningJob.id) // .attempt
    yield runningJob

  private def registerOnComplete(runningJob: Running[F]): F[Unit] =
    for
      completedJob <- jobFactory.await(runningJob)
      _            <- stateRef.update(_.removeRunning(runningJob))
      _            <- jobCompleted(completedJob) //    .start
    yield ()

  private def jobCompleted(job: Completed[F]): F[Unit] =
    for
      _ <- stateRef.update(_.complete(job))
      _ <- onComplete(job.id, job.exitCase) //  .attempt
    yield ()
