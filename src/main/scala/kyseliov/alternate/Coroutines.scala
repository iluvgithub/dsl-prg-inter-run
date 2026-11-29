package kyseliov.alternate

import cats.{ Functor, Monad }

final case class Emit[O, A](o: O, a: A)

final case class Await[I, A](k: I => A)

object Coroutines:

  type EmitF[O] = [A] =>> Emit[O, A]

  given emitFunctor[O]: Functor[EmitF[O]] = new Functor[EmitF[O]]:
    def map[A, B](fa: Emit[O, A])(f: A => B): Emit[O, B] = Emit(fa.o, f(fa.a))

  type Producer[O, M[_], A] = FreeT[EmitF[O], M, A]

  def emit[O, M[_]](o: O)(using M: Monad[M]): Producer[O, M, Unit] =
    FreeT.liftFreeT[EmitF[O], M, Unit](Emit(o, ()))

  type AwaitF[I] = [A] =>> Await[I, A]

  given awaitFunctor[I]: Functor[AwaitF[I]] = new Functor[AwaitF[I]]:
    def map[A, B](fa: Await[I, A])(f: A => B): Await[I, B] = Await(fa.k andThen f)

  type Consumer[I, M[_], A] = FreeT[AwaitF[I], M, A]

  def await[I, M[_]](using M: Monad[M]): Consumer[I, M, I] =
    FreeT.liftFreeT[AwaitF[I], M, I](Await[I, I](i => i))

  type Zap[F[_], G[_], H[_]] = [X, Y, Z] => (X => Y => Z, F[X], G[Y]) => H[Z]

  def fuseWith[F[_], G[_], H[_], M[_], A](zap: Zap[F, G, H])(
    fs: FreeT[F, M, A],
    gs: FreeT[G, M, A],
  )(
    using
    F: Functor[F],
    G: Functor[G],
    H: Functor[H],
    M: Monad[M],
  ): FreeT[H, M, A] =
    type Res = Either[A, H[FreeT[H, M, A]]]

    def go(fs0: FreeT[F, M, A], gs0: FreeT[G, M, A]): M[Res] =
      def next(fs1: FreeT[F, M, A], gs1: FreeT[G, M, A]): FreeT[H, M, A] =
        Step[H, M, A](() => go(fs1, gs1))

      M.flatMap(FreeT.resume(fs0)) { l =>
        M.flatMap(FreeT.resume(gs0)) { r =>
          (l, r) match
            case (Left(a), _) => M.pure[Res](Left(a))
            case (_, Left(a)) => M.pure[Res](Left(a))
            case (Right(fb), Right(gc)) =>
              M.pure[Res](Right(zap(
                (fs1: FreeT[F, M, A]) => (gs1: FreeT[G, M, A]) => next(fs1, gs1),
                fb,
                gc,
              )))
        }
      }

    Step[H, M, A](() => go(fs, gs))

    // ($$) :: Producer o m a -> Consumer o m a -> SafeT m a
  def connect[O, M[_], A](p: Producer[O, M, A], c: Consumer[O, M, A])(using
    M: Monad[M],
  ): FreeT.SafeT[M, A] =
    fuseWith[EmitF[O], AwaitF[O], FreeT.Identity, M, A](
      [X, Y, Z] =>
        (f: X => Y => Z, e: Emit[O, X], w: Await[O, Y]) => FreeT.Identity(f(e.a)(w.k(e.o))),
    )(p, c)
