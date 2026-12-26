package com.myway.taglessfinal.adamrosien.job.dsl

import cats.effect.{ Deferred, Fiber, Outcome, Ref }

import java.util.UUID

case class JobId(value: UUID) extends AnyVal

sealed trait Job[F[_]]
case class Scheduled[F[_]](id: JobId, task: F[Unit]) extends Job[F]
case class Running[F[_]](
  id: JobId,
  fiber: Fiber[F, Throwable, Unit],
  exitCase: Deferred[F, Outcome[F, Throwable, Unit]],
) extends Job[F]
case class Completed[F[_]](id: JobId, exitCase: Outcome[F, Throwable, Unit]) extends Job[F]

trait JobFactory[F[_]]:

  def create[A](task: F[A]): F[Scheduled[F]]

  def start(scheduled: Scheduled[F]): F[Running[F]]

  def await(running: Running[F]): F[Completed[F]]

trait JobScheduler[F[_]]:
  def schedule[A](task: F[A]): F[JobId]

trait StateJob[C[_], F[_], M[_, _]]:
  def enqueue(job: Scheduled[F]): StateJob[C, F, M]
  def dequeue: (StateJob[C, F, M], Option[Scheduled[F]])
  def addRunning(job: Running[F]): StateJob[C, F, M]
  def removeRunning(job: Running[F]): StateJob[C, F, M]
  def complete(job: Completed[F]): StateJob[C, F, M]

  def scheduledHeadOption: Option[Scheduled[F]]
  def countRunningJobs: Int
  def completedHeadOption: Option[Completed[F]]

trait Reactor[F[_]]:
  def whenAwake(
    onStart: JobId => F[Unit],
    onComplete: (JobId, Outcome[F, Throwable, Unit]) => F[Unit],
  ): F[Unit]

trait ReactorFactory[C[_], F[_], M[_, _]]:
  def makeReactor(jobFactory: JobFactory[F], stateRef: Ref[F, StateJob[C, F, M]]): Reactor[F]
