package gvolpe.pfp.ch1.interpreter

import cats.Functor
import cats.effect.kernel.Ref
import cats.syntax.functor.*
import gvolpe.pfp.ch1.dsl.Counter

object MemCounter:

  def make[F[_] : Functor : Ref.Make]: F[Counter[F]] =
    Ref.of[F, Int](0).map(makeCounter)

  private def makeCounter[F[_] : Functor](ref: Ref[F, Int]) = new Counter[F]:
    def incr: F[Unit] = ref.update(_ + 1)

    def get: F[Int] = ref.get

