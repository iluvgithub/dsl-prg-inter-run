package com.myway.taglessfinal.adamrosien.job.runner

import cats.data.Chain
import cats.effect.{ IO, IOApp, Outcome, Ref }
import com.myway.taglessfinal.adamrosien.job.dsl.{ JobFactory, JobId, Reactor, StateJob }
import com.myway.taglessfinal.adamrosien.job.interpreter.{ IoJobFactory, IoStateJobReactor }
import com.myway.taglessfinal.adamrosien.job.program.{ ChainMapStateJob, TaskOrchestrator }
import fs2.Stream

import scala.concurrent.duration.*
import scala.util.Random
object SampleMain extends IOApp.Simple:

  override def run: IO[Unit] =
    val jobFactory: JobFactory[IO] = IoJobFactory()
    val nbTasks                    = 100

    for
      refNbCompletedJobs <- Ref.of[IO, Int](0)
      startMillis        <- IO(System.currentTimeMillis())
      refState <- Ref.of[IO, StateJob[Chain, IO, Map]](
        ChainMapStateJob[IO](
          maxRunningJobs = 5,
          scheduledJobs = Chain.empty,
          runningJobs = Map.empty,
          completedJobs = Chain.empty
        )
      )
      tasks = List.range(0, nbTasks).map(i =>
        IO.sleep((Random.nextInt(1) + 100).milliseconds) >> IO.println(
          s"-->Done job <[$i/$nbTasks]> on thread ${Thread.currentThread().getName}"
        ) >> IO(i)
      )
      taskOrchestrator: Stream[IO, Unit] = TaskOrchestrator(
        jobFactory,
        refState,
        IoStateJobReactor.reactorFactoryIo[Chain, Map],
        onStart =
          id => IO.println(s"Started job <$id> on thread ${Thread.currentThread().getName}"),
        onComplete = makeOnComplete(refNbCompletedJobs, refState),
        tasks = tasks
      )
      _         <- taskOrchestrator.compile.drain
      total     <- refNbCompletedJobs.get
      endMillis <- IO(System.currentTimeMillis())
      _         <- IO.println(s"Total [$total] elapsed time:${endMillis - startMillis}")
    yield ()

  private def makeOnComplete(
    intRef: Ref[IO, Int],
    refState: Ref[IO, StateJob[Chain, IO, Map]]
  ): (JobId, Outcome[IO, Throwable, Unit]) => IO[Unit] = (id, outcome) =>
    for
      n  <- intRef.updateAndGet(_ + 1)
      st <- refState.get
      _ <- IO.println(
        s"Running(${st.countRunningJobs}) Completed ${n}th. job $id ($outcome) on thread ${Thread.currentThread().getName}"
      )
    yield ()

import cats.syntax.all.*
object SampleMain2 extends IOApp.Simple:

  override def run: IO[Unit] =
    val jobFactory: JobFactory[IO] = IoJobFactory()
    val nbTasks                    = 100

    for
      startMillis        <- IO(System.currentTimeMillis())
      refNbCompletedJobs <- Ref.of[IO, Int](0)
      refStateJob <- Ref.of[IO, StateJob[Chain, IO, Map]](
        ChainMapStateJob[IO](
          maxRunningJobs = 2,
          scheduledJobs = Chain.empty,
          runningJobs = Map.empty,
          completedJobs = Chain.empty
        )
      )
      reactor = IoStateJobReactor.reactorFactoryIo[Chain, Map].makeReactor(jobFactory, refStateJob)
      tasks = List.range(0, nbTasks).map(i =>
        IO.sleep((Random.nextInt(100) + 100).milliseconds) >> IO.println(
          s"Done job <[$i/$nbTasks]> on thread ${Thread.currentThread().getName}"
        ) >> IO(i)
      )
      scheduled <- tasks.traverse(jobFactory.create)
      _ <- refStateJob.update(state => scheduled.foldLeft(state)((s, job) => s.enqueue(job)))
      _ <- makeStream(nbTasks, refNbCompletedJobs, reactor).compile.drain

      nbTasksDone <- refNbCompletedJobs.get
      _           <- IO.println(s"Finally: tasks done:$nbTasksDone/$nbTasks")
      endMillis   <- IO(System.currentTimeMillis())
      _           <- IO.println(s"Total elapsed time:${endMillis - startMillis}")
    yield ()

  private def makeStream(nbTasks: Int, refNbCompletedJobs: Ref[IO, Int], reactor: Reactor[IO]) =
    Stream.unfoldEval[IO, Boolean, Unit](true)(keepGoing =>
      if (keepGoing)
        for
          _ <- reactor.whenAwake(
            id => IO.println(s"Started job <$id> on thread ${Thread.currentThread().getName}"),
            makeOnComplete(refNbCompletedJobs)
          )
          nbTasksDone <- refNbCompletedJobs.get
        yield Some(((), nbTasksDone < nbTasks))
      else
        IO(None)
    )

  private def makeOnComplete(refNbCompletedJobs: Ref[IO, Int])
    : (JobId, Outcome[IO, Throwable, Unit]) => IO[Unit] = (id, outcome) =>
    for {
      n <- refNbCompletedJobs.updateAndGet(_ + 1)
      threadName = "on thread ${Thread.currentThread().getName}"
      _ <-
        IO.println(s"[$n]Completed job $id: $outcome $threadName")
    } yield ()
