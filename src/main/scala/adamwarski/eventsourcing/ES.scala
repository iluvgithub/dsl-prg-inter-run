package adamwarski.eventsourcing
import cats.Monad

// https://warski.org/blog/2015/10/event-sourcing-free-monads-free-sourcing/
case class Handled[E](e: E)
sealed trait ES[E, A[_], R]:

  def flatMap[R2](f: R => ES[E, A, R2]): ES[E, A, R2] = FlatMap(this, f)

  def map[R2](f: R => R2): ES[E, A, R2] = flatMap(r => Pure(f(r)))

  // def handleEvents(
     //               modelUpdate: PartialFunction[E, ES[Nothing, A, Unit]],
     //               eventListener: PartialFunction[E, ES[E, A, Unit]]): ES[Handled[E], A, R]


final case class Pure[E, A[_], R](r: R) extends ES[E, A, R]

final case class Emit[E, A[_]](e: E) extends ES[E, A, Unit]

final case class Suspend[E, A[_], R](a: A[R]) extends ES[E, A, R]

final case class FlatMap[E, A[_], R1, R2](
  c: ES[E, A, R1],
  f: R1 => ES[E, A, R2],
) extends ES[E, A, R2]

object ES:

  given esMonad[E, A[_]]: Monad[[X] =>> ES[E, A, X]] with

    override def pure[X](x: X): ES[E, A, X] = Pure(x)

    override def flatMap[X, Y](fa: ES[E, A, X])(f: X => ES[E, A, Y]): ES[E, A, Y] = fa.flatMap(f)

    override def tailRecM[X, Y](
      x: X,
    )(f: X => ES[E, A, Either[X, Y]]): ES[E, A, Y] = // See note below
      f(x).flatMap {
        case Right(y)   => Pure(y)
        case Left(next) => tailRecM(next)(f)
      }

  def pure[E, A[_], R](r: R): ES[E, A, R] = Pure(r)

  def done[E, A[_]]: ES[E, A, Unit] = pure(())

  def emit[E, A[_]](e: E): ES[E, A, Unit] = Emit(e)

  def suspend[E, A[_], R](a: A[R]): ES[E, A, R] = Suspend(a)
