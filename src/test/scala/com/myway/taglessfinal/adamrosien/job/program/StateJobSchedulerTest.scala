package com.myway.taglessfinal.adamrosien.job.program

import cats.data.Chain

import com.myway.taglessfinal.adamrosien.job.dsl.{ JobFactory, JobId, Scheduled, StateJob }
import munit.CatsEffectSuite
import org.mockito.ArgumentMatchers.any
import org.mockito.MockitoSugar
import org.scalatest.matchers.should.Matchers
import cats.effect.{ IO, Ref }
import cats.syntax.all.*

import java.util.UUID

class StateJobSchedulerTest extends CatsEffectSuite with Matchers with MockitoSugar:
  test("creates a scheduler"):
    val jobFactory: JobFactory[IO] = mock[JobFactory[IO]]
    val scheduled                  = mock[Scheduled[IO]]
    val jobId                      = JobId(UUID.randomUUID())
    when(scheduled.id).thenReturn(jobId)
    when(jobFactory.create(any())).thenReturn(IO(scheduled))
    val stateJob: StateJob[Chain, IO, Map] = mock[StateJob[Chain, IO, Map]]
    for
      stateRef <- Ref.of[IO, StateJob[Chain, IO, Map]](stateJob)
      out      <- StateJobScheduler.scheduler(jobFactory, stateRef).schedule(IO(42))
    yield
      out shouldBe jobId
      verify(stateJob).enqueue(any())
