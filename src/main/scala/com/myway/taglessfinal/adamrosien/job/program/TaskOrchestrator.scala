package com.myway.taglessfinal.adamrosien.job.program
import cats.Monad
import cats.effect.{ Concurrent, Outcome, Ref }
import cats.syntax.all.*
import com.myway.taglessfinal.adamrosien.job.dsl.*
import fs2.Stream
object TaskOrchestrator:

  def apply[C[_], F[_]: Monad: Concurrent, M[_, _], A](
    jobFactory: JobFactory[F],
    stateRef: Ref[F, StateJob[C, F, M]],
    reactorFactory: ReactorFactory[C, F, M],
    onStart: JobId => F[Unit],
    onComplete: (JobId, Outcome[F, Throwable, Unit]) => F[Unit],
    tasks: List[F[A]],
  ): Stream[F, Unit] = {
    val APP                 = summon[Monad[F]]
    val reactor: Reactor[F] = reactorFactory.makeReactor(jobFactory, stateRef)
    val reacting
      : Stream[F, Unit] = Stream.unfoldEval[F, (Boolean, List[F[A]]), Unit]((false, tasks))(t2 =>
      if (t2._1) APP.pure(None)
      else
        for
          scheduled <- t2._2.traverse(jobFactory.create)
          _     <- stateRef.update(state => scheduled.foldLeft(state)((s, job) => s.enqueue(job)))
          state <- stateRef.get
          _ <- reactor.whenAwake(
            onStart,
            onComplete,
          )
        yield Some(
          (
            (),
            (
              state.scheduledHeadOption.isEmpty &&
                state.countRunningJobs <= 0 &&
                state.completedHeadOption.isDefined,
              Nil,
            ),
          ),
        ),
    )
    reacting
  }
