package alacarte.claude.tick

import alacarte.claude.util.{ *, given }

// ---------------------------------------------------------------------------
// A calculator monad: Incr / Recall / Clear, run against a memory cell
// ---------------------------------------------------------------------------

final case class Incr[T](n: Int, t: T)

final case class Recall[T](k: Int => T)

final case class Clear[T](t: T)

given Functor[Incr] with
  def map[A, B](x: Incr[A])(f: A => B): Incr[B] = Incr(x.n, f(x.t))

given Functor[Recall] with
  def map[A, B](x: Recall[A])(f: A => B): Recall[B] = Recall(i => f(x.k(i)))

given Functor[Clear] with
  def map[A, B](x: Clear[A])(f: A => B): Clear[B] = Clear(f(x.t))

def incr[F[_]](n: Int)(using Incr :<: F): Free[F, Unit] =
  injectT[Incr, F, Unit](Incr(n, Pure(())))

def recall[F[_]](using Recall :<: F): Free[F, Int] =
  injectT[Recall, F, Int](Recall(i => Pure(i)))

def clear[F[_]](using Clear :<: F): Free[F, Unit] =
  injectT[Clear, F, Unit](Clear(Pure(())))

def tick[F[_]](using Incr :<: F, Recall :<: F, Functor[F]): Free[F, Int] =
  for
    y <- recall[F]
    _ <- incr[F](1)
  yield y

type Mem = Int

trait Run[F[_]]:
  def runAlgebra[A](f: F[Mem => (A, Mem)]): Mem => (A, Mem)

given Run[Incr] with
  def runAlgebra[A](x: Incr[Mem => (A, Mem)]): Mem => (A, Mem) = m => x.t(m + x.n)

given Run[Recall] with
  def runAlgebra[A](x: Recall[Mem => (A, Mem)]): Mem => (A, Mem) = m => x.k(m)(m)

given Run[Clear] with
  def runAlgebra[A](x: Clear[Mem => (A, Mem)]): Mem => (A, Mem) = _ => x.t(0)

given runSum[F[_], G[_]](using rf: Run[F], rg: Run[G]): Run[F :+: G] with
  def runAlgebra[A](x: Sum[F, G, Mem => (A, Mem)]): Mem => (A, Mem) = x match
    case Sum.Inl(l) => rf.runAlgebra(l)
    case Sum.Inr(r) => rg.runAlgebra(r)

def run[F[_], A](t: Free[F, A])(using Functor[F], Run[F]): Mem => (A, Mem) =
  Free.foldTerm[F, A, Mem => (A, Mem)](a => m => (a, m), summon[Run[F]].runAlgebra)(t)

// ---------------------------------------------------------------------------
// Examples
// ---------------------------------------------------------------------------

@main def demoIncrRecalClear(): Unit =
  // Calculator monad: `run tick 4` == (4, 5)
  println(s"tick     = ${run(tick[Incr :+: Recall])(4)}")
