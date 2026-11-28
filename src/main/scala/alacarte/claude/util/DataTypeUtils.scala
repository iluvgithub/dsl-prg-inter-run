package alacarte.claude.util

import alacarte.claude.util.Free.Trampoline

import scala.annotation.tailrec

// Data types à la carte (Swierstra, JFP 2008) translated to Scala 3. https://webspace.science.uu.nl/~swier004/publications/2008-jfp.pdf

trait Functor[
  F[_],
]: // Functors and the fixed point of a functor (Haskell: newtype Expr f = In (f (Expr f)))
  def map[A, B](fa: F[A])(f: A => B): F[B]

final case class Fix[F[_]](unfix: F[Fix[F]]) // `In` in the paper

type Distribute[F[_]] = [U] => F[Trampoline[U]] => Trampoline[F[U]]
// def foldTerm[F[_], X](imp: F[X] => X, t: Free[F, X])(using F: Functor[F]): X =
def foldExpr[F[_], A](alg: F[A] => A)(e: Fix[F])(using F: Functor[F]): A = {
  val q: Free[F, Fix[F]] = lift(e.unfix)
  Free.foldTerm(foldExpr(alg), alg)(q)
}

enum Sum[
  F[_],
  G[_],
  E,
]: // Coproduct of signatures (Haskell: data (f :+: g) e = Inl (f e) | Inr (g e))
  case Inl(fe: F[E])
  case Inr(ge: G[E])

type :+:[F[_], G[_]] = [E] =>> Sum[F, G, E] // right-associative (ends in ':')

given sumFunctor[F[_], G[_]](using F: Functor[F], G: Functor[G]): Functor[F :+: G] with
  def map[A, B](x: Sum[F, G, A])(f: A => B): Sum[F, G, B] = x match
    case Sum.Inl(l) => Sum.Inl(F.map(l)(f))
    case Sum.Inr(r) => Sum.Inr(G.map(r)(f))

trait :<:[
  Sub[_],
  Sup[_],
]: // Subtyping on signatures (Haskell: class (Functor sub, Functor sup) => sub :<: sup)
  def inj[A](sub: Sub[A]): Sup[A]

  def prj[A](sup: Sup[A]): Option[Sub[A]]

trait LowPriorityInj: // f :<: (h :+: g)   if   f :<: g
  given right[F[_], G[_], H[_]](using s: F :<: G): (F :<: (H :+: G)) = new (F :<: (H :+: G)):
    def inj[A](f: F[A]): Sum[H, G, A] = Sum.Inr(s.inj(f))

    def prj[A](x: Sum[H, G, A]): Option[F[A]] = x match
      case Sum.Inr(g) => s.prj(g)
      case _          => None

object `:<:` extends LowPriorityInj:
  given refl[F[_]]: (F :<: F) =
    new (F :<: F):
      def inj[A](fa: F[A]): F[A] = fa

      def prj[A](fa: F[A]): Option[F[A]] = Some(fa)

  // f :<: (f :+: g)
  given left[F[_], G[_]]: (F :<: (F :+: G)) =
    new (F :<: (F :+: G)):
      def inj[A](f: F[A]): Sum[F, G, A] = Sum.Inl(f)

      def prj[A](x: Sum[F, G, A]): Option[F[A]] = x match
        case Sum.Inl(f) => Some(f)
        case _          => None

def inject[G[_], F[_]](g: G[Fix[F]])(using s: G :<: F): Fix[F] = Fix(s.inj(g))

// "match" in the paper
def matchE[G[_], F[_]](e: Fix[F])(using s: G :<: F): Option[G[Fix[F]]] = s.prj(e.unfix)

// ---------------------------------------------------------------------------
// Monads: the free monad Term f (Haskell: data Term f a = Pure a | Impure (f (Term f a)))
// ---------------------------------------------------------------------------

sealed trait Free[F[_], A]:
  def flatMap[B](g: A => Free[F, B]): Free[F, B] = FlatMap(this, g)

  def map[B](f: A => B)(using Functor[F]): Free[F, B] = flatMap(a => Pure(f(a)))

case class Pure[F[_], A](a: A) extends Free[F, A]

case class Impure[F[_], A](t: F[Free[F, A]]) extends Free[F, A]

case class FlatMap[F[_], X, A](fx: Free[F, X], g: X => Free[F, A]) extends Free[F, A]

def injectT[G[_], F[_], A](g: G[Free[F, A]])(using s: G :<: F): Free[F, A] =
  Impure(s.inj(g))

def lift[F[_], A](fa: F[A])(using F: Functor[F]): Free[F, A] = Impure(F.map(fa)(Pure(_)))

object Free:

  def foldTerm[F[_], A, B](pure: A => B, imp: F[B] => B)(t: Free[F, A])(using F: Functor[F]): B =
    foldTermRec(imp, t.map(pure))

  def foldTermRec[F[_], B](imp: F[B] => B, t: Free[F, B])(using F: Functor[F]): B =
    resume(t) match
      case Right(b) => b
      case Left(fx) => imp(F.map(fx)(foldTermRec(imp, _)))

  @tailrec
  def resume[F[_], A](free: Free[F, A])(using F: Functor[F]): Either[F[Free[F, A]], A] =
    free match
      case Pure(a)    => Right(a)
      case Impure(fs) => Left(fs)
      case FlatMap(m, f) =>
        m match
          case Pure(a)         => resume(f(a))
          case Impure(fc)      => Left(F.map(fc)(_.flatMap(f)))
          case FlatMap(m1, f1) => resume(m1.flatMap(z => f1(z).flatMap(f)))

  import alacarte.claude.util.MonadSyntax.{ *, given }

  def foldMap[F[_], G[_], A](t: Free[F, A])(nt: [X] => F[X] => G[X])(using
    F: Functor[F],
    G: Monad[G],
  ): G[A] =
    G.tailRecM[Free[F, A], A](t) { current =>
      resume(current) match
        case Right(a) => G.pure(Right(a))

        case Left(fx) => G.map(nt(fx))(Left(_))
    }

  given Functor[Function0] with
    def map[A, B](a: () => A)(f: A => B): () => B = () => f(a())

  type Trampoline[A] = Free[Function0, A]

  def done[A](a: A): Trampoline[A] = Pure(a)

  def more[A](k: () => Trampoline[A]): Trampoline[A] = Impure(k)

  def run[A](fa: Trampoline[A]): A =
    // val nt: [X] => (() => X) => Id[X] = [X] => (thunk: () => X) => thunk()
    foldMap[Function0, MonadSyntax.Id, A](fa)([X] => (thunk: () => X) => thunk())
