package com.myway.taglessfinal.adamrosien.job.interpreter

import cats.effect.{ IO, Outcome, Ref }
import com.myway.taglessfinal.adamrosien.job.dsl.*
import com.myway.taglessfinal.adamrosien.job.program.NextJobStarter

object IoStateJobReactor:

  def doWhenAwake[C[_], M[_, _]](nextJobStarter: NextJobStarter[C, IO, M])
    : IO[Option[Running[IO]]] = 
      val io: IO[Option[Running[IO]]] = nextJobStarter.startNextJob    
      io.iterateUntil(_.isEmpty)  
  

  def reactorFactoryIo[C[_], M[_, _]]: ReactorFactory[C, IO, M] = new ReactorFactory[C, IO, M]:
    override def makeReactor(
      jobFactory: JobFactory[IO],
      stateRef: Ref[IO, StateJob[C, IO, M]]
    ): Reactor[IO] =
      new Reactor[IO]:
        override def whenAwake(
          onStart: JobId => IO[Unit],
          onComplete: (JobId, Outcome[IO, Throwable, Unit]) => IO[Unit]
        ): IO[Unit] =
          doWhenAwake(NextJobStarter[C, IO, M](jobFactory, stateRef, onStart, onComplete, _.start.void )).void
