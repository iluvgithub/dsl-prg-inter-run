package com.myway.taglessfinal.adamrosien.job.program

import cats.Monad
import cats.effect.{ Outcome, Ref }
import com.myway.taglessfinal.adamrosien.job.dsl.{
  Completed,
  JobFactory,
  JobId,
  Running,
  Scheduled,
  StateJob,
}

import cats.syntax.all.*
case class NextJobStarter[C[_], F[_]: Monad, M[_, _]](
  jobFactory: JobFactory[F],
  stateRef: Ref[F, StateJob[C, F, M]],
  onStart: JobId => F[Unit],
  onComplete: (JobId, Outcome[F, Throwable, Unit]) => F[Unit],
):

  def startNextJob: F[Option[Running[F]]] =
    for
      optJob  <- stateRef.modify(_.dequeue)
      running <- optJob.traverse(startJob)
    yield running

  private def startJob(scheduled: Scheduled[F]): F[Running[F]] =
    for
      runningJob <- jobFactory.start(scheduled)
      _          <- stateRef.update(_.addRunning(runningJob))
      _          <- registerOnComplete(runningJob)
      _          <- onStart(runningJob.id) // .attempt
    yield runningJob

  private def registerOnComplete(job: Running[F]): F[Unit] =
    jobFactory.await(job).flatMap(jobCompleted) //    .start

  private def jobCompleted(job: Completed[F]): F[Unit] =
    stateRef.update(_.complete(job)).flatTap(_ =>
      onComplete(job.id, job.exitCase),
      //  .attempt
    )
