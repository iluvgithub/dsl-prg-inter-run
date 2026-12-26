package com.myway.taglessfinal.adamrosien.job.program

import cats.Id
import cats.data.Chain
import com.myway.taglessfinal.adamrosien.job.dsl.{ Completed, Running, Scheduled, StateJob }
import munit.CatsEffectSuite
import org.mockito.MockitoSugar
import org.scalatest.matchers.should.Matchers

class ChainMapStateJobTest extends CatsEffectSuite with Matchers with MockitoSugar:

  val state: StateJob[Chain, Id, Map] = ChainMapStateJob[Id](1, Chain(), Map(), Chain())

  test("enqueue / dequeue "):
    val job: Scheduled[Id] = mock[Scheduled[Id]]
    val newState           = state.enqueue(job)
    newState.scheduledJobs.headOption shouldBe Some(job)

    val (newState2, opt) = newState.dequeue
    newState2.scheduledJobs.headOption shouldBe None
    opt shouldBe Some(job)

  test("running / won't dequeue, then complete then dequeue "):
    val job: Scheduled[Id] = mock[Scheduled[Id]]
    val run: Running[Id]   = mock[Running[Id]]
    val newState           = state.enqueue(job).addRunning(run)

    val (_, opt) = newState.dequeue
    opt shouldBe None

    val newState2 = newState.removeRunning(run)
    val (_, opt2) = newState2.dequeue
    opt2 shouldBe Some(job)

  test("complete "):
    val job: Completed[Id]                 = mock[Completed[Id]]
    val newState: StateJob[Chain, Id, Map] = state.complete(job)
    newState.completedJobs.headOption shouldBe Some(job)
