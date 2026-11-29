package freeman.comonad
// Scala 3 translation of the sample code in
// "Declarative UIs are the Future — And the Future is Comonadic!" (Phil Freeman)
//
// Run with:  scala-cli run ComonadicUI.scala

// ---------------------------------------------------------------------------
// Type classes (the paper relies on Haskell's Functor / Monad / Comonad)
// ---------------------------------------------------------------------------

trait Functor[F[_]]:
  extension [A](fa: F[A]) def map[B](f: A => B): F[B]

trait Monad[M[_]] extends Functor[M]:
  def pure[A](a: A): M[A]

  extension [A](ma: M[A]) def flatMap[B](f: A => M[B]): M[B]
  extension [A](ma: M[A]) def map[B](f: A => B): M[B] = ma.flatMap(a => pure(f(a)))

// Figure 1: class Functor w => Comonad w
trait Comonad[W[_]] extends Functor[W]:
  extension [A](wa: W[A])
    def extract: A
    def duplicate: W[W[A]]
    def extend[B](f: W[A] => B): W[B] = wa.duplicate.map(f)
    def map[B](f: A => B): W[B]       = extend(x => f(extract))

// ---------------------------------------------------------------------------
// 1. Motivation: the Store comonad
// ---------------------------------------------------------------------------

final case class Store[S, A](here: S, view: S => A)

object Store:
  // Figure 1: instance Comonad (Store s)
  given storeComonad[S]: Comonad[[A] =>> Store[S, A]] with
    extension [A](w: Store[S, A])
      //  def map[B](f: A => B): Store[S, B] = Store(w.here, w.view.andThen(f))
      def extract: A                       = w.view(w.here)
      def duplicate: Store[S, Store[S, A]] = Store(w.here, next => Store(next, w.view))

// move :: s -> Store s a -> Store s a
def move[S, A](s: S, store: Store[S, A]): Store[S, A] =
  store.duplicate.view(s)

// ---------------------------------------------------------------------------
// 2. Figure 2: the Co w monad (Kmett 2011)
// ---------------------------------------------------------------------------

// newtype Co w a = Co { runCo :: forall r. w (a -> r) -> r }
// (rank-2 polymorphism becomes a polymorphic method on a trait)
trait Co[W[_], A]:
  def runCo[R](w: W[A => R]): R

object Co:
  // instance Comonad w => Monad (Co w)
  given coMonad[W[_]](using W: Comonad[W]): Monad[[A] =>> Co[W, A]] with
    def pure[A](a: A): Co[W, A] = new Co[W, A]:
      def runCo[R](w: W[A => R]): R = W.extract(w)(a)

    extension [A](co: Co[W, A])
      def flatMap[B](f: A => Co[W, B]): Co[W, B] = new Co[W, B]:
        def runCo[R](w: W[B => R]): R =
          co.runCo(W.extend(w)(wb => (a: A) => f(a).runCo(wb)))

// select :: Comonad w => Co w (a -> b) -> w a -> w b
def select[W[_], A, B](co: Co[W, A => B], w: W[A])(using W: Comonad[W]): W[B] =
  // dist fs f = fmap (f $) fs
  def dist(fs: W[A]): (A => B) => W[B] = f => W.map(fs)(f)

  co.runCo[W[B]](W.extend(w)(dist))

// ---------------------------------------------------------------------------
// 3.1 The Store comonad: Co (Store s) ≅ State s
// ---------------------------------------------------------------------------

// moveT :: s -> Co (Store s) ()
def moveT[S](s: S): Co[[A] =>> Store[S, A], Unit] =
  new Co[[A] =>> Store[S, A], Unit]:
    def runCo[R](w: Store[S, Unit => R]): R = w.view(s)(())

// ---------------------------------------------------------------------------
// 3.2 Moore machines
// ---------------------------------------------------------------------------

// data Moore i a = Moore a (i -> Moore i a)
final case class Moore[I, A](head: A, next: I => Moore[I, A])

object Moore:
  given mooreComonad[I]: Comonad[[A] =>> Moore[I, A]] with
    extension [A](m: Moore[I, A])
      // def map[B](f: A => B): Moore[I, B] = Moore(f(m.head), i => m.next(i).map(f))
      def extract: A = m.head
      // Laziness comes for free: `next` is a function, so futures are
      // only unfolded when an input is supplied.
      def duplicate: Moore[I, Moore[I, A]] = Moore(m, i => m.next(i).duplicate)

// ---------------------------------------------------------------------------
// 3.3 The Cofree comonad
// ---------------------------------------------------------------------------

// data Cofree f a = Cofree a (f (Cofree f a))
final case class Cofree[F[_], A](head: A, tail: F[Cofree[F, A]])

object Cofree:
  given cofreeComonad[F[_]](using F: Functor[F]): Comonad[[A] =>> Cofree[F, A]] with
    extension [A](c: Cofree[F, A])
      // def map[B](f: A => B): Cofree[F, B] =
      // Cofree(f(c.head), F.map(c.tail)(t => t.map(f)))
      def extract: A = c.head
      def duplicate: Cofree[F, Cofree[F, A]] =
        Cofree(c, F.map(c.tail)(t => t.duplicate))

// ---------------------------------------------------------------------------
// 4.1 Sums
// ---------------------------------------------------------------------------

// data Sum f g a = Sum Bool (f a) (g a)
final case class Sum[F[_], G[_], A](left: Boolean, fa: F[A], ga: G[A])

object Sum:
  // The paper defers the proof of Theorem 1 to Freeman (2017); this is the
  // standard instance: `left` says which component is currently visible.
  given sumComonad[F[_], G[_]](using F: Comonad[F], G: Comonad[G]): Comonad[[A] =>> Sum[F, G, A]]
  with
    extension [A](s: Sum[F, G, A])
      // def map[B](f: A => B): Sum[F, G, B] =
      // Sum(s.left, F.map(s.fa)(f), G.map(s.ga)(f))
      def extract: A =
        if s.left then F.extract(s.fa) else G.extract(s.ga)
      def duplicate: Sum[F, G, Sum[F, G, A]] =
        Sum(
          s.left,
          F.extend(s.fa)(f => Sum(true, f, s.ga)),
          G.extend(s.ga)(g => Sum(false, s.fa, g)),
        )

// ---------------------------------------------------------------------------
// 4.2 Day convolution
// ---------------------------------------------------------------------------

// data Day f g a = forall x y. Day (x -> y -> a) (f x) (g y)
// The existential quantifier becomes abstract type members.
trait Day[F[_], G[_], A]:
  type X
  type Y

  def combine: (X, Y) => A

  def left: F[X]

  def right: G[Y]

object Day:
  def apply[F[_], G[_], X0, Y0, A](c: (X0, Y0) => A, l: F[X0], r: G[Y0]): Day[F, G, A] =
    new Day[F, G, A]:
      type X = X0
      type Y = Y0

      def combine: (X0, Y0) => A = c

      def left: F[X0] = l

      def right: G[Y0] = r

  // Theorem 2: the Day convolution of two comonads is a comonad.
  given dayComonad[F[_], G[_]](using F: Comonad[F], G: Comonad[G]): Comonad[[A] =>> Day[F, G, A]]
  with
    extension [A](d: Day[F, G, A])
      // def map[B](f: A => B): Day[F, G, B] =
      // Day[F, G, d.X, d.Y, B]((x, y) => f(d.combine(x, y)), d.left, d.right)
      def extract: A =
        d.combine(F.extract(d.left), G.extract(d.right))
      def duplicate: Day[F, G, Day[F, G, A]] =
        Day[F, G, F[d.X], G[d.Y], Day[F, G, A]](
          (fx, gy) => Day[F, G, d.X, d.Y, A](d.combine, fx, gy),
          F.duplicate(d.left),
          G.duplicate(d.right),
        )

// ---------------------------------------------------------------------------
// Small demo
// ---------------------------------------------------------------------------

def counter(n: Int): Moore[Boolean, Int] =
  Moore(n, up => counter(if up then n + 1 else n - 1))

@main def demo(): Unit =
  // Store: state is an Int, view renders it
  val ui = Store(0, (n: Int) => s"count = $n")
  println(move(5, ui).extract) // count = 5

  // Co (Store s) as State: set the state to 7 via moveT
  val stored = Store(0, (n: Int) => (_: Unit) => n)
  println(moveT(7).runCo(stored)) // 7

  // Moore machine: user input drives transitions
  println(counter(0).next(true).next(true).next(false).extract) // 1
