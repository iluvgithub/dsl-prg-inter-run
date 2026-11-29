package kyseliov.alternate

import cats.{ Functor, Monad }

import scala.annotation.tailrec

sealed trait FreeT[F[_], M[_], A]:

  def flatMap[B](f: A => FreeT[F, M, B]): FreeT[F, M, B] = Gosub[F, M, B, A](() => this, f)

  def map[B](f: A => B)(using Monad[M]): FreeT[F, M, B] = flatMap(a => FreeT.pure[F, M, B](f(a)))

final case class Step[F[_], M[_], A](run: () => M[Either[A, F[FreeT[F, M, A]]]])
    extends FreeT[F, M, A]

final case class Gosub[F[_], M[_], A, B](m: () => FreeT[F, M, B], f: B => FreeT[F, M, A])
    extends FreeT[F, M, A]

object FreeT:

  def pure[F[_], M[_], A](a: A)(using M: Monad[M]): FreeT[F, M, A] =
    Step[F, M, A](() => M.pure[Either[A, F[FreeT[F, M, A]]]](Left(a)))
  def liftFreeT[F[_], M[_], A](fa: F[A])(using F: Functor[F], M: Monad[M]): FreeT[F, M, A] =
    Step[F, M, A](() =>
      M.pure[Either[A, F[FreeT[F, M, A]]]](Right(F.map(fa)(a => pure[F, M, A](a)))),
    )

  def lift[F[_], M[_], A](ma: M[A])(using M: Monad[M]): FreeT[F, M, A] =
    Step[F, M, A](() => M.map[A, Either[A, F[FreeT[F, M, A]]]](ma)(a => Left(a)))

  def resume[F[_], M[_], A](ft: FreeT[F, M, A])(using
    F: Functor[F],
    M: Monad[M],
  ): M[Either[A, F[FreeT[F, M, A]]]] =
    type Out  = Either[A, F[FreeT[F, M, A]]]
    type Next = Either[FreeT[F, M, A], Out]
    M.tailRecM[FreeT[F, M, A], Out](ft) {
      case Step(run) =>
        M.map[Out, Next](run())(out => Right(out))
      case Gosub(m, f) =>
        m() match
          case Step(run1) =>
            M.flatMap(run1()) {
              case Left(a)   => M.pure[Next](Left(f(a)))
              case Right(fc) => M.pure[Next](Right(Right(F.map(fc)(h => h.flatMap(f)))))
            }
          case Gosub(m1, f1) =>
            M.pure[Next](Left(m1().flatMap(z => f1(z).flatMap(f))))
    }

  final case class Identity[A](value: A)

  def tailRec[A, B](a: A)(f: A => Either[A, B]): B =
    @tailrec def go(e: Either[A, B]): B = e match
      case Left(next) => go(f(next))
      case Right(b)   => b

    go(f(a))

  type SafeT[M[_], A] = FreeT[Identity, M, A]

  given identityMonadRec: Monad[Identity] = new Monad[Identity]:
    def pure[A](a: A): Identity[A]                                       = Identity(a)
    def flatMap[A, B](ma: Identity[A])(f: A => Identity[B]): Identity[B] = f(ma.value)
    def tailRecM[A, B](a: A)(f: A => Identity[Either[A, B]]): Identity[B] =
      Identity(tailRec(a)(x => f(x).value))
