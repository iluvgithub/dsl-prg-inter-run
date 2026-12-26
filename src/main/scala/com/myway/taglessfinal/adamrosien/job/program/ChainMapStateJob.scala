package com.myway.taglessfinal.adamrosien.job.program

import cats.data.Chain
import com.myway.taglessfinal.adamrosien.job.dsl.*

case class ChainMapStateJob[F[_]](
  maxRunningJobs: Int,
  override val scheduledJobs: Chain[Scheduled[F]],
  override val runningJobs: Map[JobId, Running[F]],
  override val completedJobs: Chain[Completed[F]],
) extends StateJob[Chain, F, Map]:

  override def enqueue(job: Scheduled[F]): StateJob[Chain, F, Map] =
    this.copy(scheduledJobs = scheduledJobs :+ job)

  override def dequeue: (StateJob[Chain, F, Map], Option[Scheduled[F]]) =
    if (runningJobs.size >= maxRunningJobs) this -> None
    else scheduledJobs.uncons match {
      case Some((head, tail)) => copy(scheduledJobs = tail) -> Some(head)
      case None               => this                       -> None
    }

  override def addRunning(job: Running[F]): StateJob[Chain, F, Map] = {
    // check is an already running job exists
    this.copy(runningJobs = runningJobs - job.id + (job.id -> job))
  }

  override def removeRunning(job: Running[F]): StateJob[Chain, F, Map] = {
    // check is an already running job exists
    this.copy(runningJobs = runningJobs - job.id)
  }

  override def complete(job: Completed[F]): StateJob[Chain, F, Map] =
    this.copy(completedJobs = completedJobs :+ job)
