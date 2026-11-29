package freeman

//> using scala 3.3.4
//
// "Stack Safety for Free" (Phil Freeman, 2015) -- all code examples translated to Scala 3.
//
// Run with:  scala-cli run StackSafetyForFree.scala
//
// Translation conventions
// -----------------------
// * PureScript's `Either a b` is Scala's `Either[A, B]`; the constructors keep their paper meaning
//   (`Left`/`Right` of the *naive* Free = done/suspended; `Left`/`Right` for `tailRecM` = continue/done).
// * `tailRecM f a` becomes `tailRecM(a)(f)` (idiomatic Scala argument order); `runFree phi free`
//   becomes `runFree(free)(phi)` for better type inference.
// * PureScript's `Exists (GosubF f a)` is replaced by a hidden type parameter on the `Gosub` case class.
// * `Unit -> a` thunks become `() => A`.
// * `forall a. f a -> g a` becomes a Scala 3 polymorphic function type `[A] => F[A] => G[A]`.
// * `$$` is called `connect`.
// * Things the paper only describes in prose or as a bare signature (fuseWith, hoistFreeT, the ListT
//   instances, nat/oneOf/empty/zip, a few type class instances) are filled in; they are marked "(not shown in paper)".
// * Higher-kinded type lambdas are spelled out with `[A] =>> ...`; the `Eff` monad is a minimal stand-in
//   for PureScript's `Eff` (a thunk), and `Ref` stands in for `STRef`.

import scala.annotation.tailrec

// =====================================================================================================
// 0. Prelude: type classes and data types that the paper takes from PureScript's standard libraries
// =====================================================================================================

trait Functor[F[_]]:
  def map[A, B](fa: F[A])(f: A => B): F[B]

trait Monad[M[_]] extends Functor[M]:
  def pure[A](a: A): M[A]
  def flatMap[A, B](ma: M[A])(f: A => M[B]): M[B]
  def map[A, B](ma: M[A])(f: A => B): M[B] = flatMap(ma)(a => pure(f(a)))

object Monad:
  def apply[M[_]](using M: Monad[M]): Monad[M] = M

/**
 * class (Monad m) <= MonadRec m -- the law (not checkable by the compiler) is: the stack usage of
 * `tailRecM(a)(f)` is at most a constant multiple of the stack usage of `f` itself.
 */
trait MonadRec[M[_]] extends Monad[M]:
  def tailRecM[A, B](a: A)(f: A => M[Either[A, B]]): M[B]

object MonadRec:
  def apply[M[_]](using M: MonadRec[M]): MonadRec[M] = M

trait MonadTrans[T[_[_], _]]:
  def lift[M[_], A](ma: M[A])(using Monad[M]): T[M, A]

trait Monoid[W]:
  def empty: W
  def combine(x: W, y: W): W

/** Monad syntax (for-comprehensions) for any type with a Monad instance. */
extension [M[_], A](ma: M[A])(using M: Monad[M])
  def flatMap[B](f: A => M[B]): M[B] = M.flatMap(ma)(f)
  def map[B](f: A => B): M[B]        = M.map(ma)(f)

/** type MMorph f g = forall a. f a -> g a */
type MMorph[F[_], G[_]] = [A] => F[A] => G[A]

// ---- Identity ------------------------------------------------------------------------------------

final case class Identity[A](value: A)

def runIdentity[A](i: Identity[A]): A = i.value

// ---- tailRec: a generic tail-recursive function --------------------------------------------------

def tailRec[A, B](a: A)(f: A => Either[A, B]): B =
  @tailrec def go(e: Either[A, B]): B = e match
    case Left(next) => go(f(next))
    case Right(b)   => b
  go(f(a))

object Identity:
  /** tailRec itself gives a valid MonadRec instance for Identity */
  given identityMonadRec: MonadRec[Identity] = new MonadRec[Identity]:
    def pure[A](a: A): Identity[A]                                       = Identity(a)
    def flatMap[A, B](ma: Identity[A])(f: A => Identity[B]): Identity[B] = f(ma.value)
    def tailRecM[A, B](a: A)(f: A => Identity[Either[A, B]]): Identity[B] =
      Identity(tailRec(a)(x => f(x).value))

/** forever :: MonadRec m => m a -> m b */
def forever[M[_], A, B](ma: M[A])(using M: MonadRec[M]): M[B] =
  M.tailRecM[Unit, B](())(_ => M.map[A, Either[Unit, B]](ma)(_ => Left(())))

// ---- A minimal Eff monad (thunk) and mutable reference (stand-ins for PureScript's Eff / STRef) --------

final class Eff[A](val unsafeRun: () => A)

object Eff:
  def apply[A](thunk: => A): Eff[A] = new Eff(() => thunk)

  /** Eff is a valid MonadRec: tailRecM is a loop. */
  given effMonadRec: MonadRec[Eff] = new MonadRec[Eff]:
    def pure[A](a: A): Eff[A]                             = Eff(a)
    def flatMap[A, B](ma: Eff[A])(f: A => Eff[B]): Eff[B] = Eff(f(ma.unsafeRun()).unsafeRun())
    def tailRecM[A, B](a: A)(f: A => Eff[Either[A, B]]): Eff[B] =
      Eff {
        var current           = a
        var result: Option[B] = None
        while result.isEmpty do
          f(current).unsafeRun() match
            case Left(next) => current = next
            case Right(b)   => result = Some(b)
        result.get
      }

final class Ref[A](var value: A)

def log(message: String): Eff[Unit] = Eff(println(message))
// the paper's `print` (renamed so it cannot clash with Predef.print)
def putStrLn[A](a: A): Eff[Unit] = Eff(println(a.toString))

// ---- StateT (the instance shown in the paper) ------------------------------------------------------

final case class StateT[S, M[_], A](run: S => M[(A, S)])

given stateTMonadRec[S, M[_]](using M: MonadRec[M]): MonadRec[[A] =>> StateT[S, M, A]] =
  new MonadRec[[A] =>> StateT[S, M, A]]:
    def pure[A](a: A): StateT[S, M, A] = StateT[S, M, A](s => M.pure((a, s)))
    def flatMap[A, B](sa: StateT[S, M, A])(f: A => StateT[S, M, B]): StateT[S, M, B] =
      StateT[S, M, B](s => M.flatMap(sa.run(s)) { case (a, s1) => f(a).run(s1) })
    // tailRecM f a = StateT \s -> tailRecM f' (Tuple a s)
    def tailRecM[A, B](a: A)(f: A => StateT[S, M, Either[A, B]]): StateT[S, M, B] =
      StateT[S, M, B] { s =>
        M.tailRecM[(A, S), (B, S)]((a, s)) { case (a1, s1) =>
          M.map(f(a1).run(s1)) { case (m, s2) =>
            m match
              case Left(next) => Left((next, s2))
              case Right(b)   => Right((b, s2))
          }
        }
      }

// ---- WriterT (not shown in paper, but used by powWriter and runListT) ---------------------------------

final case class WriterT[W, M[_], A](run: M[(A, W)])

object WriterT:
  def lift[W, M[_], A](ma: M[A])(using M: Monad[M], W: Monoid[W]): WriterT[W, M, A] =
    WriterT(M.map(ma)(a => (a, W.empty)))
  def tell[W, M[_]](w: W)(using M: Monad[M]): WriterT[W, M, Unit] =
    WriterT(M.pure(((), w)))

type Writer[W, A] = WriterT[W, Identity, A]

given writerTMonadRec[W, M[_]](using
  W: Monoid[W],
  M: MonadRec[M],
): MonadRec[[A] =>> WriterT[W, M, A]] =
  new MonadRec[[A] =>> WriterT[W, M, A]]:
    def pure[A](a: A): WriterT[W, M, A] = WriterT(M.pure((a, W.empty)))
    def flatMap[A, B](wa: WriterT[W, M, A])(f: A => WriterT[W, M, B]): WriterT[W, M, B] =
      WriterT(M.flatMap(wa.run) { case (a, w1) =>
        M.map(f(a).run) { case (b, w2) => (b, W.combine(w1, w2)) }
      })
    def tailRecM[A, B](a: A)(f: A => WriterT[W, M, Either[A, B]]): WriterT[W, M, B] =
      WriterT(M.tailRecM[(A, W), (B, W)]((a, W.empty)) { case (a1, w) =>
        M.map(f(a1).run) { case (m, w1) =>
          val w2 = W.combine(w, w1)
          m match
            case Left(next) => Left((next, w2))
            case Right(b)   => Right((b, w2))
        }
      })

/** The Product monoid of the paper (renamed to avoid clashing with scala.Product). */
final case class Mult(value: Int)

given multMonoid: Monoid[Mult] = new Monoid[Mult]:
  def empty: Mult                     = Mult(1)
  def combine(x: Mult, y: Mult): Mult = Mult(x.value * y.value)

given listMonoid[A]: Monoid[List[A]] = new Monoid[List[A]]:
  def empty: List[A]                           = Nil
  def combine(x: List[A], y: List[A]): List[A] = x ++ y

// ---- The base functors used in the paper -------------------------------------------------------------

/** data CounterF a = Increment a | Read (Int -> a) | Reset a */
enum CounterF[A]:
  case Increment(next: A)
  case Read(k: Int => A)
  case Reset(next: A)

given counterFFunctor: Functor[CounterF] = new Functor[CounterF]:
  def map[A, B](fa: CounterF[A])(f: A => B): CounterF[B] = fa match
    case CounterF.Increment(a) => CounterF.Increment(f(a))
    case CounterF.Read(k)      => CounterF.Read(k andThen f)
    case CounterF.Reset(a)     => CounterF.Reset(f(a))

/** data Emit o a = Emit o a */
final case class Emit[O, A](o: O, a: A)
type EmitF[O] = [A] =>> Emit[O, A]

given emitFunctor[O]: Functor[EmitF[O]] = new Functor[EmitF[O]]:
  def map[A, B](fa: Emit[O, A])(f: A => B): Emit[O, B] = Emit(fa.o, f(fa.a))

/** data Await i a = Await (i -> a) */
final case class Await[I, A](k: I => A)
type AwaitF[I] = [A] =>> Await[I, A]

given awaitFunctor[I]: Functor[AwaitF[I]] = new Functor[AwaitF[I]]:
  def map[A, B](fa: Await[I, A])(f: A => B): Await[I, B] = Await(fa.k andThen f)

// =====================================================================================================
// 1. Computing with Free Monads  (the naive implementation)
// =====================================================================================================

object NaiveFree:

  // newtype Free f a = Free (Either a (f (Free f a)))
  final case class Free[F[_], A](resume: Either[A, F[Free[F, A]]])

  def pure[F[_], A](a: A): Free[F, A] = Free(Left(a))

  def liftFree[F[_], A](fa: F[A])(using F: Functor[F]): Free[F, A] =
    Free(Right(F.map(fa)(a => pure[F, A](a))))

  // runFree phi = either return ((>>= (runFree phi)) <<< phi) <<< resume
  def runFree[F[_], M[_], A](free: Free[F, A])(phi: F[Free[F, A]] => M[Free[F, A]])(using
    M: Monad[M],
  ): M[A] =
    free.resume match
      case Left(a)   => M.pure(a)
      case Right(fs) => M.flatMap(phi(fs))(next => runFree[F, M, A](next)(phi))

  // "The Free f type constructor is made into a Monad for any Functor f"  (not shown in paper)
  given freeMonad[F[_]](using F: Functor[F]): Monad[[A] =>> Free[F, A]] =
    new Monad[[A] =>> Free[F, A]]:
      def pure[A](a: A): Free[F, A] = NaiveFree.pure[F, A](a)
      def flatMap[A, B](fa: Free[F, A])(f: A => Free[F, B]): Free[F, B] =
        fa.resume match
          case Left(a)   => f(a)
          case Right(fs) => Free(Right(F.map(fs)(next => flatMap(next)(f))))

  // ---- the Counter example ----

  type Counter[A] = Free[CounterF, A]

  def increment: Counter[Unit] = liftFree[CounterF, Unit](CounterF.Increment(()))
  def read: Counter[Int]       = liftFree[CounterF, Int](CounterF.Read((n: Int) => n))
  def reset: Counter[Unit]     = liftFree[CounterF, Unit](CounterF.Reset(()))

  val readAndReset: Counter[Int] =
    for
      current <- read
      _       <- reset
    yield current

  // runCounter :: STRef h Int -> Counter a -> Eff (st :: ST h | eff) a
  def runCounter[A](ref: Ref[Int])(counter: Counter[A]): Eff[A] =
    def go(op: CounterF[Counter[A]]): Eff[Counter[A]] = op match
      case CounterF.Increment(a) =>
        Eff { ref.value += 1; a }
      case CounterF.Read(k) =>
        Eff(k(ref.value))
      case CounterF.Reset(a) =>
        Eff { ref.value = 0; a }
    runFree[CounterF, Eff, A](counter)(go)

// =====================================================================================================
// 2. Free Monad Transformers  (the naive implementation)
// =====================================================================================================

object NaiveFreeT:

  // newtype FreeT f m a = FreeT (m (Either a (f (FreeT f m a))))
  final case class FreeT[F[_], M[_], A](resumeT: M[Either[A, F[FreeT[F, M, A]]]])

  def pure[F[_], M[_], A](a: A)(using M: Monad[M]): FreeT[F, M, A] =
    FreeT(M.pure[Either[A, F[FreeT[F, M, A]]]](Left(a)))

  def liftFreeT[F[_], M[_], A](fa: F[A])(using F: Functor[F], M: Monad[M]): FreeT[F, M, A] =
    FreeT(M.pure[Either[A, F[FreeT[F, M, A]]]](Right(F.map(fa)(a => pure[F, M, A](a)))))

  def lift[F[_], M[_], A](ma: M[A])(using M: Monad[M]): FreeT[F, M, A] =
    FreeT(M.map[A, Either[A, F[FreeT[F, M, A]]]](ma)(a => Left(a)))

  // runFreeT phi = either return ((>>= (runFreeT phi)) <<< phi) <=< resumeT
  def runFreeT[F[_], M[_], A](ft: FreeT[F, M, A])(phi: F[FreeT[F, M, A]] => M[FreeT[F, M, A]])(using
    M: Monad[M],
  ): M[A] =
    M.flatMap(ft.resumeT) {
      case Left(a)   => M.pure(a)
      case Right(fs) => M.flatMap(phi(fs))(next => runFreeT[F, M, A](next)(phi))
    }

  // instance functorFreeT :: (Functor f, Functor m) => Functor (FreeT f m)
  // map f = FreeT <<< map (bimap f (map (map f))) <<< resumeT
  def mapFreeT[F[_], M[_], A, B](ft: FreeT[F, M, A])(f: A => B)(using
    F: Functor[F],
    M: Functor[M],
  ): FreeT[F, M, B] =
    FreeT(M.map(ft.resumeT) {
      case Left(a)   => Left(f(a))
      case Right(fs) => Right(F.map(fs)(next => mapFreeT[F, M, A, B](next)(f)))
    })

  // Apply (apply = ap), Applicative (pure = FreeT <<< pure <<< Left), Bind and Monad
  given freeTMonad[F[_], M[_]](using F: Functor[F], M: Monad[M]): Monad[[A] =>> FreeT[F, M, A]] =
    new Monad[[A] =>> FreeT[F, M, A]]:
      def pure[A](a: A): FreeT[F, M, A] = NaiveFreeT.pure[F, M, A](a)
      def flatMap[A, B](fa: FreeT[F, M, A])(f: A => FreeT[F, M, B]): FreeT[F, M, B] =
        FreeT(M.flatMap(fa.resumeT) {
          case Left(a) => f(a).resumeT
          case Right(fs) =>
            M.pure[Either[B, F[FreeT[F, M, B]]]](Right(F.map(fs)(next => flatMap(next)(f))))
        })

  // instance monadTransFreeT :: (Functor f) => MonadTrans (FreeT f)
  given freeTMonadTrans[F[_]]: MonadTrans[[M[_], A] =>> FreeT[F, M, A]] =
    new MonadTrans[[M[_], A] =>> FreeT[F, M, A]]:
      def lift[M[_], A](ma: M[A])(using Monad[M]): FreeT[F, M, A] = NaiveFreeT.lift[F, M, A](ma)

  // ---- the CounterT example ----

  type CounterT[M[_], A] = FreeT[CounterF, M, A]

  def incrementT[M[_]](using Monad[M]): CounterT[M, Unit] =
    liftFreeT[CounterF, M, Unit](CounterF.Increment(()))
  def readT[M[_]](using Monad[M]): CounterT[M, Int] =
    liftFreeT[CounterF, M, Int](CounterF.Read((n: Int) => n))
  def resetT[M[_]](using Monad[M]): CounterT[M, Unit] =
    liftFreeT[CounterF, M, Unit](CounterF.Reset(()))

  // readAndResetT :: CounterT (Eff (console :: CONSOLE | eff)) Int
  val readAndResetT: CounterT[Eff, Int] =
    for
      current <- readT[Eff]
      _       <- lift[CounterF, Eff, Unit](log(s"The current value is $current"))
      _       <- resetT[Eff]
    yield current

// =====================================================================================================
// 3. Tail Recursive Monads
// =====================================================================================================

object TailRecursion:

  // pow, relying on the compiler's tail-call elimination (@tailrec makes Scala check it)
  def powDirect(n: Int, p: Int): Int =
    @tailrec def go(t: (Int, Int)): Int = t match
      case (acc, 0) => acc
      case (acc, q) => go((acc * n, q - 1))
    go((1, p))

  // pow, using tailRec so that we no longer rely on the optimisation
  def pow(n: Int, p: Int): Int =
    def go(t: (Int, Int)): Either[(Int, Int), Int] = t match
      case (acc, 0) => Right(acc)
      case (acc, q) => Left((acc * n, q - 1))
    tailRec((1, p))(go)

  private val WM = MonadRec[[X] =>> Writer[Mult, X]]

  // powWriter, naive: the recursive call is inside the Writer monad's bind => stack overflow for large inputs
  def powWriterNaive(n: Int)(m: Int): Writer[Mult, Unit] =
    if m == 0 then WM.pure(())
    else WM.flatMap(WriterT.tell[Mult, Identity](Mult(n)))(_ => powWriterNaive(n)(m - 1))

  // powWriter, safe: all recursion goes through tailRecM
  def powWriter(n: Int)(m0: Int): Writer[Mult, Unit] =
    def go(m: Int): Writer[Mult, Either[Int, Unit]] =
      if m == 0 then WM.pure(Right(()))
      else WM.map(WriterT.tell[Mult, Identity](Mult(n)))(_ => Left(m - 1))
    WM.tailRecM(m0)(go)

// =====================================================================================================
// 4. Interpreting Free Monads Safely  (Free with deferred binds: the `Gosub` technique)
// =====================================================================================================

object SafeFree:

  // data Free f a = Free (Either a (f (Free f a))) | Gosub (Exists (GosubF f a))
  // The existential is hidden as the type parameter B of Gosub.
  sealed abstract class Free[F[_], A]:
    def flatMap[B](f: A => Free[F, B]): Free[F, B] = Gosub[F, B, A](() => this, f)
    def map[B](f: A => B): Free[F, B]              = flatMap(a => pure[F, B](f(a)))

  final case class Step[F[_], A](step: Either[A, F[Free[F, A]]]) extends Free[F, A]
  // newtype GosubF f a b = GosubF (Unit -> Free f b) (b -> Free f a)
  final case class Gosub[F[_], A, B](m: () => Free[F, B], f: B => Free[F, A]) extends Free[F, A]

  def pure[F[_], A](a: A): Free[F, A] = Step[F, A](Left(a))

  def liftFree[F[_], A](fa: F[A])(using F: Functor[F]): Free[F, A] =
    Step[F, A](Right(F.map(fa)(a => pure[F, A](a))))

  // resume (Bjarnason): performs the first step of a computation, unpacking deferred binds.
  // As in purescript-free: Left = a suspension, Right = a final value.
  @tailrec
  def resume[F[_], A](free: Free[F, A])(using F: Functor[F]): Either[F[Free[F, A]], A] =
    free match
      case Step(Left(a))   => Right(a)
      case Step(Right(fs)) => Left(fs)
      case Gosub(m, f) =>
        m() match
          case Step(Left(a))   => resume(f(a))
          case Step(Right(fc)) => Left(F.map(fc)(h => h.flatMap(f)))
          case Gosub(m1, f1)   => resume(m1().flatMap(z => f1(z).flatMap(f)))

  // runFree phi = tailRecM \m -> case resume m of ...
  def runFree[F[_], M[_], A](free: Free[F, A])(phi: F[Free[F, A]] => M[Free[F, A]])(
    using
    F: Functor[F],
    M: MonadRec[M],
  ): M[A] =
    M.tailRecM[Free[F, A], A](free) { m =>
      resume(m) match
        case Left(fs) => M.map[Free[F, A], Either[Free[F, A], A]](phi(fs))(next => Left(next))
        case Right(a) => M.pure[Either[Free[F, A], A]](Right(a))
    }

  given freeMonad[F[_]]: Monad[[A] =>> Free[F, A]] = new Monad[[A] =>> Free[F, A]]:
    def pure[A](a: A): Free[F, A]                                     = SafeFree.pure[F, A](a)
    def flatMap[A, B](fa: Free[F, A])(f: A => Free[F, B]): Free[F, B] = fa.flatMap(f)

// =====================================================================================================
// 5. Stack-Safe Free Monad Transformers, and SafeT
// =====================================================================================================

object SafeFreeT:

  // data FreeT f m a
  //   = FreeT (Unit -> m (Either a (f (FreeT f m a))))
  //   | Gosub (Exists (GosubF f m a))
  sealed abstract class FreeT[F[_], M[_], A]:
    // binds are deferred by nesting Gosub constructors: no Monad[M] needed to build computations
    def flatMap[B](f: A => FreeT[F, M, B]): FreeT[F, M, B] = Gosub[F, M, B, A](() => this, f)
    def map[B](f: A => B)(using Monad[M]): FreeT[F, M, B]  = flatMap(a => pure[F, M, B](f(a)))

  // The computation under the first constructor is thunked: necessary to avoid stack overflow during construction.
  final case class Step[F[_], M[_], A](run: () => M[Either[A, F[FreeT[F, M, A]]]])
      extends FreeT[F, M, A]
  // data GosubF f m b a = GosubF (Unit -> FreeT f m a) (a -> FreeT f m b)
  final case class Gosub[F[_], M[_], A, B](m: () => FreeT[F, M, B], f: B => FreeT[F, M, A])
      extends FreeT[F, M, A]

  def pure[F[_], M[_], A](a: A)(using M: Monad[M]): FreeT[F, M, A] =
    Step[F, M, A](() => M.pure[Either[A, F[FreeT[F, M, A]]]](Left(a)))

  def liftFreeT[F[_], M[_], A](fa: F[A])(using F: Functor[F], M: Monad[M]): FreeT[F, M, A] =
    Step[F, M, A](() =>
      M.pure[Either[A, F[FreeT[F, M, A]]]](Right(F.map(fa)(a => pure[F, M, A](a)))),
    )

  def lift[F[_], M[_], A](ma: M[A])(using M: Monad[M]): FreeT[F, M, A] =
    Step[F, M, A](() => M.map[A, Either[A, F[FreeT[F, M, A]]]](ma)(a => Left(a)))

  // Monad instance; also MonadRec, which is what makes `forever` & co. usable inside FreeT (not shown in paper)
  given freeTMonadRec[F[_], M[_]](using M: Monad[M]): MonadRec[[A] =>> FreeT[F, M, A]] =
    new MonadRec[[A] =>> FreeT[F, M, A]]:
      def pure[A](a: A): FreeT[F, M, A] = SafeFreeT.pure[F, M, A](a)
      def flatMap[A, B](fa: FreeT[F, M, A])(f: A => FreeT[F, M, B]): FreeT[F, M, B] = fa.flatMap(f)
      def tailRecM[A, B](a: A)(f: A => FreeT[F, M, Either[A, B]]): FreeT[F, M, B] =
        f(a).flatMap[B] {
          case Left(next) => tailRecM(next)(f)
          case Right(b)   => SafeFreeT.pure[F, M, B](b)
        }

  given freeTMonadTrans[F[_]]: MonadTrans[[M[_], A] =>> FreeT[F, M, A]] =
    new MonadTrans[[M[_], A] =>> FreeT[F, M, A]]:
      def lift[M[_], A](ma: M[A])(using Monad[M]): FreeT[F, M, A] = SafeFreeT.lift[F, M, A](ma)

  // Bjarnason's resume, generalised to FreeT, using tailRecM to express the (monadic) tail recursion.
  def resume[F[_], M[_], A](ft: FreeT[F, M, A])(using
    F: Functor[F],
    M: MonadRec[M],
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

  // runFreeT interp = tailRecM (go <=< resume)
  def runFreeT[F[_], M[_], A](ft: FreeT[F, M, A])(interp: F[FreeT[F, M, A]] => M[FreeT[F, M, A]])(
    using
    F: Functor[F],
    M: MonadRec[M],
  ): M[A] =
    M.tailRecM[FreeT[F, M, A], A](ft) { t =>
      M.flatMap(resume(t)) {
        case Left(a)   => M.pure[Either[FreeT[F, M, A], A]](Right(a))
        case Right(fc) => M.map[FreeT[F, M, A], Either[FreeT[F, M, A], A]](interp(fc))(c => Left(c))
      }
    }

  // hoistFreeT :: (m ~> n) -> FreeT f m a -> FreeT f n a   (not shown in paper)
  def hoistFreeT[F[_], M[_], N[_], A](nt: MMorph[M, N])(ft: FreeT[F, M, A])(
    using
    F: Functor[F],
    N: Functor[N],
  ): FreeT[F, N, A] =
    ft match
      case Step(run) =>
        Step[F, N, A](() =>
          N.map[Either[A, F[FreeT[F, M, A]]], Either[A, F[FreeT[F, N, A]]]](nt(run())) {
            case Left(a)   => Left(a)
            case Right(fc) => Right(F.map(fc)(next => hoistFreeT[F, M, N, A](nt)(next)))
          },
        )
      case g: Gosub[F, M, A, b] =>
        Gosub[F, N, A, b](
          () => hoistFreeT[F, M, N, b](nt)(g.m()),
          x => hoistFreeT[F, M, N, A](nt)(g.f(x)),
        )

  // ---- Stack Safety for Free: SafeT ----

  type SafeT[M[_], A] = FreeT[Identity, M, A]

  def runSafeT[M[_], A](st: SafeT[M, A])(using M: MonadRec[M]): M[A] =
    runFreeT[Identity, M, A](st)(i => M.pure(runIdentity(i)))

  // Without safety: a deeply nested, branching computation in Eff overflows the stack. With SafeT it runs in constant stack.
  // NOTE: as written in the paper, `go` makes two recursive calls, so it is exponential; it is a demonstration, not for running.
  def unsafeMain: Eff[Unit] =
    def go(n: Int): Eff[Unit] =
      if n <= 0 then Eff(())
      else
        for
          _ <- putStrLn(n)
          _ <- go(n - 2)
          _ <- go(n - 1)
        yield ()
    go(100000)

  def safeMain: Eff[Unit] =
    def go(n: Int): SafeT[Eff, Unit] =
      if n <= 0 then pure[Identity, Eff, Unit](())
      else
        for
          _ <- lift[Identity, Eff, Unit](putStrLn(n))
          _ <- go(n - 2)
          _ <- go(n - 1)
        yield ()
    runSafeT[Eff, Unit](go(100000))

// =====================================================================================================
// 6. Application: Coroutines
// =====================================================================================================

object Coroutines:
  import SafeFreeT.{ *, given }

  type Producer[O, M[_], A] = FreeT[EmitF[O], M, A]
  type Consumer[I, M[_], A] = FreeT[AwaitF[I], M, A]

  def emit[O, M[_]](o: O)(using M: Monad[M]): Producer[O, M, Unit] =
    liftFreeT[EmitF[O], M, Unit](Emit(o, ()))

  def await[I, M[_]](using M: Monad[M]): Consumer[I, M, I] =
    liftFreeT[AwaitF[I], M, I](Await[I, I](i => i))

  // producer = forever do lift (log "Emitting a value..."); emit "Hello World"
  val producer: Producer[String, Eff, Unit] =
    forever[[X] =>> Producer[String, Eff, X], Unit, Unit](
      lift[EmitF[String], Eff, Unit](log("Emitting a value..."))
        .flatMap(_ => emit[String, Eff]("Hello World")),
    )

  // consumer = forever do s <- await; lift (print s)     (PureScript's `Show a` is replaced by toString)
  def consumer[A]: Consumer[A, Eff, Unit] =
    forever[[X] =>> Consumer[A, Eff, X], Unit, Unit](
      await[A, Eff].flatMap(s => lift[AwaitF[A], Eff, Unit](putStrLn(s))),
    )

  // fuseWith :: (forall a b c. (a -> b -> c) -> f a -> g b -> h c) -> FreeT f m a -> FreeT g m a -> FreeT h m a
  // (implementation as in purescript-coroutines; not shown in paper)
  type Zap[F[_], G[_], H[_]] = [X, Y, Z] => (X => Y => Z, F[X], G[Y]) => H[Z]

  def fuseWith[F[_], G[_], H[_], M[_], A](zap: Zap[F, G, H])(
    fs: FreeT[F, M, A],
    gs: FreeT[G, M, A],
  )(
    using
    F: Functor[F],
    G: Functor[G],
    H: Functor[H],
    M: MonadRec[M],
  ): FreeT[H, M, A] =
    type Res = Either[A, H[FreeT[H, M, A]]]

    def go(fs0: FreeT[F, M, A], gs0: FreeT[G, M, A]): M[Res] =
      def next(fs1: FreeT[F, M, A], gs1: FreeT[G, M, A]): FreeT[H, M, A] =
        Step[H, M, A](() => go(fs1, gs1))
      M.flatMap(resume(fs0)) { l =>
        M.flatMap(resume(gs0)) { r =>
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
    M: MonadRec[M],
  ): SafeT[M, A] =
    fuseWith[EmitF[O], AwaitF[O], Identity, M, A](
      [X, Y, Z] => (f: X => Y => Z, e: Emit[O, X], w: Await[O, Y]) => Identity(f(e.a)(w.k(e.o))),
    )(p, c)

  // main = runSafeT (producer $$ consumer)
  // Runs forever: an infinite stream of "Hello World", interleaved with "Emitting a value..." in constant stack.
  def infiniteDemo: Eff[Unit] =
    runSafeT[Eff, Unit](connect[String, Eff, Unit](producer, consumer[String]))

  // A finite variant that is safe to run: emits 1..n, then the consumer stops with the producer.
  def counting(n: Int): Producer[Int, Eff, Unit] =
    MonadRec[[X] =>> Producer[Int, Eff, X]].tailRecM[Int, Unit](1) { i =>
      if i > n then pure[EmitF[Int], Eff, Either[Int, Unit]](Right(()))
      else emit[Int, Eff](i).map[Either[Int, Unit]](_ => Left(i + 1))
    }

  def finiteDemo: Eff[Unit] =
    runSafeT[Eff, Unit](connect[Int, Eff, Unit](counting(5), consumer[Int]))

// =====================================================================================================
// 7. Application: List Monad Transformer
// =====================================================================================================

object NaiveListT:
  // data ListF a t = Nil | Cons a t
  // newtype ListT m a = ListT (m (ListF a (ListT m a)))
  enum ListF[+A, +T]:
    case Nil
    case Cons(head: A, tail: T)

  final case class ListT[M[_], A](run: M[ListF[A, ListT[M, A]]])

  // data ListF a r t = Nil r | Cons a t
  // newtype ListT m a r = ListT (m (ListF a r (ListT m a r)))
  enum ListFR[+A, +R, +T]:
    case Nil(result: R)
    case Cons(head: A, tail: T)

  final case class ListTR[M[_], A, R](run: M[ListFR[A, R, ListTR[M, A, R]]])

object ListTransformer:
  import SafeFreeT.{ *, given }
  import Coroutines.*

  // newtype ListT m a = ListT (Producer a m Unit)
  final case class ListT[M[_], A](run: Producer[A, M, Unit])

  // data EmitMaybe o a = Emit o a | Stall a
  // newtype ListT m a = ListT (FreeT (EmitMaybe a) m Unit)       -- the variant that supports `filter`
  enum EmitMaybe[O, A]:
    case Emit(o: O, a: A)
    case Stall(a: A)

  type EmitMaybeF[O] = [A] =>> EmitMaybe[O, A]

  final case class ListTWithStall[M[_], A](run: FreeT[EmitMaybeF[A], M, Unit])

  // empty: a computation which fails; a producer which halts immediately without emitting any values
  def empty[M[_], A](using M: Monad[M]): ListT[M, A] =
    ListT(pure[EmitF[A], M, Unit](()))

  // oneOf: a producer which emits each element of the input list in order
  def oneOf[M[_], A](as: List[A])(using M: Monad[M]): ListT[M, A] =
    ListT(as.foldLeft(pure[EmitF[A], M, Unit](()))((acc, a) => acc.flatMap(_ => emit[A, M](a))))

  // nat: a producer which emits the naturals in order (starting at 1 here)
  def nat[M[_]](using M: MonadRec[M]): ListT[M, Int] =
    ListT(
      MonadRec[[X] =>> Producer[Int, M, X]].tailRecM[Int, Unit](1) { n =>
        emit[Int, M](n).map[Either[Int, Unit]](_ => Left(n + 1))
      },
    )

  // lift an effect of the base monad into ListT (not shown in paper)
  def liftL[M[_], A](ma: M[A])(using M: MonadRec[M]): ListT[M, A] =
    ListT(lift[EmitF[A], M, A](ma).flatMap(a => emit[A, M](a)))

  // concatMap on producers, used for the Monad instance ("details omitted" in the paper)
  private def concatMap[M[_], A, B](p: Producer[A, M, Unit])(f: A => Producer[B, M, Unit])(
    using M: MonadRec[M],
  ): Producer[B, M, Unit] =
    lift[EmitF[B], M, Either[Unit, Emit[A, Producer[A, M, Unit]]]](resume[EmitF[A], M, Unit](p))
      .flatMap[Unit] {
        case Left(_)              => pure[EmitF[B], M, Unit](())
        case Right(Emit(a, rest)) => f(a).flatMap(_ => concatMap(rest)(f))
      }

  given listTMonad[M[_]](using M: MonadRec[M]): Monad[[A] =>> ListT[M, A]] =
    new Monad[[A] =>> ListT[M, A]]:
      def pure[A](a: A): ListT[M, A] = ListT(emit[A, M](a))
      def flatMap[A, B](la: ListT[M, A])(f: A => ListT[M, B]): ListT[M, B] =
        ListT(concatMap(la.run)(a => f(a).run))

  // zip, by fusing two producers using fuseWith
  def zip[M[_], A, B](la: ListT[M, A], lb: ListT[M, B])(using M: MonadRec[M]): ListT[M, (A, B)] =
    ListT(
      fuseWith[EmitF[A], EmitF[B], EmitF[(A, B)], M, Unit](
        [X, Y, Z] =>
          (f: X => Y => Z, ea: Emit[A, X], eb: Emit[B, Y]) => Emit((ea.o, eb.o), f(ea.a)(eb.a)),
      )(la.run, lb.run),
    )

  // runListT (producer) = execWriterT $ hoistFreeT lift producer $$ consumer
  // (the paper's snippet omits the runSafeT that is needed between `$$` and execWriterT)
  def runListT[M[_], A](l: ListT[M, A])(using M: MonadRec[M]): M[List[A]] =
    type W[X] = WriterT[List[A], M, X]

    val hoisted: Producer[A, W, Unit] =
      hoistFreeT[EmitF[A], M, W, Unit](
        [X] => (mx: M[X]) => WriterT.lift[List[A], M, X](mx),
      )(l.run)

    // consumer = forever do a <- await; lift (tell (singleton a))
    val consumerStep: Consumer[A, W, Unit] =
      await[A, W].flatMap(a => lift[AwaitF[A], W, Unit](WriterT.tell[List[A], M](List(a))))
    val consumer: Consumer[A, W, Unit] =
      forever[[X] =>> Consumer[A, W, X], Unit, Unit](consumerStep)

    val written: W[Unit] = runSafeT[W, Unit](connect[A, W, Unit](hoisted, consumer))
    M.map(written.run)(_._2)

  // triples: enumerates an infinite collection of Pythagorean triples and prints them as they are found.
  // Runs forever, so it is only defined here (see `runListT` and the demo below for something finite).
  def triples: ListT[Eff, List[Int]] =
    def candidate(x: Int, y: Int, z: Int): ListT[Eff, List[Int]] =
      if x * x == y * y + z * z then
        liftL[Eff, Unit](putStrLn(List(x, y, z))).map(_ => List(x, y, z))
      else empty[Eff, List[Int]]

    for
      x <- nat[Eff]
      y <- oneOf[Eff, Int]((1 to x).toList)
      z <- oneOf[Eff, Int]((1 to y).toList)
      t <- candidate(x, y, z)
    yield t

// =====================================================================================================
// 8. Application: Lifting Control Operators
// =====================================================================================================

object ControlOperators:
  import SafeFreeT.{ *, given }

  // replicateM_: not stack-safe for large inputs
  def replicateM_[M[_], A](n: Int, ma: M[A])(using M: Monad[M]): M[Unit] =
    if n == 0 then M.pure(())
    else M.flatMap(ma)(_ => replicateM_(n - 1, ma))

  // safeReplicateM_ = runSafeT (replicateM_ n (lift m))
  def safeReplicateM_[M[_], A](n: Int, ma: M[A])(using M: MonadRec[M]): M[Unit] =
    type S[X] = SafeT[M, X]
    runSafeT[M, Unit](replicateM_[S, A](n, lift[Identity, M, A](ma)))

  // class Operator o where mapO :: forall m n. MMorph n m -> MMorph m n -> o n -> o m
  trait Operator[O[_[_]]]:
    def mapO[M[_], N[_]](to: MMorph[N, M], fro: MMorph[M, N])(o: O[N]): O[M]

  // (forall t. (Monad t) => o t)
  trait PolyOp[O[_[_]]]:
    def apply[T[_]](using Monad[T]): O[T]

  // safely o = mapO runProcess lift o
  def safely[O[_[_]], M[_]](o: PolyOp[O])(using op: Operator[O], M: MonadRec[M]): O[M] =
    type N[X] = SafeT[M, X]
    val to: MMorph[N, M]  = [A] => (n: N[A]) => runSafeT[M, A](n)
    val fro: MMorph[M, N] = [A] => (m: M[A]) => lift[Identity, M, A](m)
    op.mapO[M, N](to, fro)(o.apply[N])

  // newtype Replicator m = Replicator (forall a. Int -> m a -> m Unit)
  final case class Replicator[M[_]](run: [A] => (Int, M[A]) => M[Unit])

  given replicatorOperator: Operator[Replicator] = new Operator[Replicator]:
    def mapO[M[_], N[_]](to: MMorph[N, M], fro: MMorph[M, N])(r: Replicator[N]): Replicator[M] =
      Replicator[M]([A] => (n: Int, m: M[A]) => to(r.run(n, fro(m))))

  val replicatorOp: PolyOp[Replicator] = new PolyOp[Replicator]:
    def apply[T[_]](using Monad[T]): Replicator[T] =
      Replicator[T]([B] => (k: Int, m: T[B]) => replicateM_[T, B](k, m))

  // safeReplicateM_ = runReplicator (safely (Replicator replicateM_))
  def safeReplicateM2_[M[_], A](n: Int, ma: M[A])(using M: MonadRec[M]): M[Unit] =
    val replicator: Replicator[M] = safely[Replicator, M](replicatorOp)
    replicator.run(n, ma)

// =====================================================================================================
// 9. Further Work: completely-iterative monads
// =====================================================================================================

/**
 * newtype IterT m a = IterT (m (Either a (IterT m a))) -- where the fixed point is the greatest
 * fixed point
 */
final case class IterT[M[_], A](run: M[Either[A, IterT[M, A]]])

// =====================================================================================================
// Demos (finite ones only): scala-cli run StackSafetyForFree.scala
// =====================================================================================================

def demoNaiveCounter(): Unit =
  val ref    = new Ref(3)
  val result = NaiveFree.runCounter(ref)(NaiveFree.readAndReset).unsafeRun()
  println(s"[naive Free] readAndReset returned $result, counter is now ${ref.value}")

def demoPow(): Unit =
  println(
    s"[tailRec] pow(2, 10) = ${TailRecursion.pow(2, 10)} (direct: ${TailRecursion.powDirect(2, 10)})",
  )
  try
    TailRecursion.powWriterNaive(1)(1_000_000)
    println("[naive powWriter] finished?!")
  catch case _: StackOverflowError => println("[naive powWriter] stack overflow, as expected")
  val Mult(r) = TailRecursion.powWriter(1)(1_000_000).run.value._2
  println(s"[safe powWriter, 1_000_000 steps] ok, product = $r")

def demoSafeFree(): Unit =
  import SafeFree.given
  val ref  = new Ref(0)
  val inc  = SafeFree.liftFree[CounterF, Unit](CounterF.Increment(()))
  val prog = ControlOperators.replicateM_[[X] =>> SafeFree.Free[CounterF, X], Unit](1_000_000, inc)
  SafeFree.runFree[CounterF, Eff, Unit](prog) {
    case CounterF.Increment(next) => Eff { ref.value += 1; next }
    case CounterF.Read(k)         => Eff(k(ref.value))
    case CounterF.Reset(next)     => Eff { ref.value = 0; next }
  }.unsafeRun()
  println(s"[safe Free] 1_000_000 increments interpreted in Eff, counter = ${ref.value}")

def demoControlOperators(): Unit =
  val ref             = new Ref(0)
  val bump: Eff[Unit] = Eff { ref.value += 1 }
  try
    ControlOperators.replicateM_[Eff, Unit](1_000_000, bump).unsafeRun()
    println("[replicateM_ on Eff] finished?!")
  catch case _: StackOverflowError => println("[replicateM_ on Eff] stack overflow, as expected")
  ref.value = 0
  ControlOperators.safeReplicateM_[Eff, Unit](1_000_000, bump).unsafeRun()
  println(s"[safeReplicateM_] counter = ${ref.value}")
  ref.value = 0
  ControlOperators.safeReplicateM2_[Eff, Unit](1_000_000, bump).unsafeRun()
  println(s"[safeReplicateM2_ via safely] counter = ${ref.value}")

def demoCoroutines(): Unit =
  println("[coroutines] finite producer 1..5 fused with an infinite consumer:")
  Coroutines.finiteDemo.unsafeRun()

def demoListT(): Unit =
  import ListTransformer.{ *, given }
  val small: ListT[Eff, Int] =
    for
      x <- oneOf[Eff, Int](List(1, 2, 3))
      y <- oneOf[Eff, Int](List(10, 20))
    yield x + y
  println(s"[ListT] runListT => ${runListT(small).unsafeRun()}")
  println(
    s"[ListT] zip      => ${runListT(zip(oneOf[Eff, Int](List(1, 2, 3)), oneOf[Eff, String](List("a", "b")))).unsafeRun()}",
  )

def oldstackSafetyDemo(): Unit =
  demoNaiveCounter()
  demoPow()
  demoSafeFree()
  demoControlOperators()
  demoCoroutines()
  demoListT()

@main def stackSafetyDemo(): Unit =
  demoCoroutines()
