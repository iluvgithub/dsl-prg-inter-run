package com.myway.taglessfinal.adamrosien.job.program
import cats.syntax.all.*
import cats.data.Chain
import cats.effect.{ IO, Outcome, Ref }
import com.myway.taglessfinal.adamrosien.job.dsl.{ JobFactory, JobId, Scheduled, StateJob }
import com.myway.taglessfinal.adamrosien.job.interpreter.IoJobFactory
import munit.CatsEffectSuite
import org.mockito.ArgumentMatchers.any
import org.mockito.{ ArgumentCaptor, MockitoSugar }
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.DurationInt

class NextJobStarterTest extends CatsEffectSuite with Matchers with MockitoSugar:

  val jobFactory: JobFactory[IO] = IoJobFactory()

  test("starts the next queued job and records its completion using IO monad"):
    val onStart: JobId => IO[Unit] = mock[JobId => IO[Unit]]
    when(onStart.apply(any())).thenReturn(IO(()))
    val onComplete: (JobId, Outcome[IO, Throwable, Unit]) => IO[Unit] =
      mock[(JobId, Outcome[IO, Throwable, Unit]) => IO[Unit]]
    when(onComplete.apply(any[JobId](), any[Outcome[IO, Throwable, Unit]]())).thenReturn(IO(()))
    val jobIdCaptor   = ArgumentCaptor.forClass(classOf[JobId])
    val outcomeCaptor = ArgumentCaptor.forClass(classOf[Outcome[IO, Throwable, Unit]])
    for
      schedJob <- jobFactory.create(IO(42))
      stateJob: StateJob[Chain, IO, Map] = ChainMapStateJob[IO](1, Chain(schedJob), Map(), Chain())
      ref <- Ref[IO].of(stateJob)
      nextJobStarter = NextJobStarter(jobFactory, ref, onStart, onComplete)
      optRunning       <- nextJobStarter.startNextJob
      nbRunningJobs    <- ref.get.map(_.countRunningJobs)
      optCompletedJobs <- ref.get.map(_.completedHeadOption)
    yield {
      optRunning.isDefined shouldBe true
      optRunning.get.id shouldBe schedJob.id
      verify(onStart).apply(schedJob.id)
      verify(onComplete).apply(jobIdCaptor.capture(), outcomeCaptor.capture())
      jobIdCaptor.getValue shouldBe schedJob.id
      outcomeCaptor.getValue.isSuccess shouldBe true
      nbRunningJobs shouldBe 0
      optCompletedJobs.isDefined shouldBe true
    }

  test("empty queued job"):
    val stateJob: StateJob[Chain, IO, Map] = ChainMapStateJob[IO](1, Chain(), Map(), Chain())
    val onStart: JobId => IO[Unit]         = j => IO(println(s"debug on start:${j}"))
    val onComplete: (JobId, Outcome[IO, Throwable, Unit]) => IO[Unit] = {
      case (_, _) => IO(())
    }
    for
      ref <- Ref[IO].of(stateJob)
      nextJobStarter = NextJobStarter(jobFactory, ref, onStart, onComplete)
      running <- nextJobStarter.startNextJob
    yield running shouldBe None
