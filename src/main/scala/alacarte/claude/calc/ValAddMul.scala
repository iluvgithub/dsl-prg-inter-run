package alacarte.claude.calc

import alacarte.claude.util.{ *, given }

// ---------------------------------------------------------------------------
// Expression signatures, smart constructors
// ---------------------------------------------------------------------------

trait Field[A]:
  def fromA(n: A): A

  def add(x: A, y: A): A

  def mul(x: A, y: A): A

final case class Val[A, E](n: A)

final case class Add[E](l: E, r: E)

final case class Mul[E](l: E, r: E)

given valFunctor[U]: Functor[[X] =>> Val[U, X]] with
  def map[A, B](v: Val[U, A])(f: A => B): Val[U, B] = Val(v.n)

given Functor[Add] with
  def map[A, B](a: Add[A])(f: A => B): Add[B] = Add(f(a.l), f(a.r))

given Functor[Mul] with
  def map[A, B](m: Mul[A])(f: A => B): Mul[B] = Mul(f(m.l), f(m.r))

def fromValue[U, F[_]](n: U)(using ev: ([X] =>> Val[U, X]) :<: F): Fix[F] =
  inject[[X] =>> Val[U, X], F](Val[U, Fix[F]](n))
def add[F[_]](x: Fix[F], y: Fix[F])(using Add :<: F): Fix[F] = inject[Add, F](Add(x, y))
def mul[F[_]](x: Fix[F], y: Fix[F])(using Mul :<: F): Fix[F] = inject[Mul, F](Mul(x, y))

trait Eval[Z, F[_]]: // generic algebra F[Z] => Z
  def evalAlgebra(f: F[Z]): Z

given givenEvalVal[A]: Eval[A, [X] =>> Val[A, X]] with
  def evalAlgebra(v: Val[A, A]): A = v.n

given givenEvalAdd[E](using field: Field[E]): Eval[E, Add] with
  def evalAlgebra(a: Add[E]): E = field.add(a.l, a.r)

given givenEvalMult[E](using field: Field[E]): Eval[E, Mul] with
  def evalAlgebra(m: Mul[E]): E = field.mul(m.l, m.r)

given evalSum[E, F[_], G[_]](using ef: Eval[E, F], eg: Eval[E, G]): Eval[E, F :+: G] with

  def evalAlgebra(x: Sum[F, G, E]): E = x match
    case Sum.Inl(l) => ef.evalAlgebra(l)
    case Sum.Inr(r) => eg.evalAlgebra(r)

def eval[A, F[_]](e: Fix[F])(using Functor[F], Eval[A, F]): A =
  foldExpr[F, A](summon[Eval[A, F]].evalAlgebra)(e)

// ---------------------------------------------------------------------------
// Rendering (class Render f where render :: Render g => f (Expr g) -> String)
// ---------------------------------------------------------------------------

trait Render[F[_]]:
  def render[G[_]](f: F[Fix[G]])(using Render[G]): String

def pretty[F[_]](e: Fix[F])(using r: Render[F]): String = r.render(e.unfix)

given givenRender[U]: Render[[X] =>> Val[U, X]] with
  def render[G[_]](v: Val[U, Fix[G]])(using Render[G]): String = v.n.toString

given Render[Add] with
  def render[G[_]](a: Add[Fix[G]])(using Render[G]): String =
    s"(${pretty(a.l)} + ${pretty(a.r)})"

given Render[Mul] with
  def render[G[_]](m: Mul[Fix[G]])(using Render[G]): String =
    s"(${pretty(m.l)} * ${pretty(m.r)})"

given renderSum[F[_], G[_]](using rf: Render[F], rg: Render[G]): Render[F :+: G] with
  def render[H[_]](x: Sum[F, G, Fix[H]])(using Render[H]): String = x match
    case Sum.Inl(l) => rf.render(l)
    case Sum.Inr(r) => rg.render(r)

// ---------------------------------------------------------------------------
// Pattern matching on injected values: distribution
// ---------------------------------------------------------------------------

def distr[F[_]](t: Fix[F])(using Add :<: F, Mul :<: F): Option[Fix[F]] =
  for
    m <- matchE[Mul, F](t)
    a = m.l
    b = m.r
    ad <- matchE[Add, F](b)
  yield add(mul(a, ad.l), mul(a, ad.r))

def undistr[F[_]](t: Fix[F])(using Add :<: F, Mul :<: F): Option[Fix[F]] =
  for
    m <- matchE[Add, F](t)
    x = m.l
    y = m.r
    ax <- matchE[Mul, F](x)
    ay <- matchE[Mul, F](y)
    if ax.l == ay.l
  yield mul(ax.l, add(ax.r, ay.r))

given Field[Int] with
  def fromA(n: Int): Int = n

  def add(x: Int, y: Int): Int = x + y

  def mul(x: Int, y: Int): Int = x * y

given Field[Double] with
  def fromA(n: Double): Double = n

  def add(x: Double, y: Double): Double = x + y

  def mul(x: Double, y: Double): Double = x * y

@main def demoValAddMul(): Unit =

  type ValInt[X] = Val[Int, X]
  val x: Fix[ValInt :+: Add]         = add(fromValue(30000), add(fromValue(1330), fromValue(7)))
  val y: Fix[ValInt :+: Add :+: Mul] = mul(fromValue(80), add(fromValue(5), fromValue(4)))
  val z: Fix[ValInt :+: Add :+: Mul] = distr(y).get
  println(s"eval x   = ${eval(x)}") // 31337

  println(s"pretty x = ${pretty(x)}") // (30000 + (1330 + 7))

  // Adding multiplication: Val :+: Add :+: Mul
  println(s"eval y   = ${eval(y)}")   // 720
  println(s"pretty y = ${pretty(y)}") // (80 * (5 + 4))

  // Distribution via pattern matching with prj
  println(s"distr y  = ${distr(y).map(pretty(_))}") // Some(((80 * 5) + (80 * 4)))
  println(s"distr z  = ${pretty(z)}")
  println(s"distr y0  = ${undistr(z).map(pretty(_))}")

  type ValDouble[X] = Val[Double, X]
  val d: Fix[ValDouble :+: Add] = add(fromValue(30000.0), add(fromValue(1330.0), fromValue(7.0)))
  println(s"eval d   = ${eval(d)}") //  31337.0
