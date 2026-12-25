package com.myway.taglessfinal.adamrosien.dsl

import cats.effect.{ Deferred, Fiber, IO, Outcome }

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
