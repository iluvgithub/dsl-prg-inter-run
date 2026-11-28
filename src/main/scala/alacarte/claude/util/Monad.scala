package alacarte.claude.util

trait Monad[M[_]] :

  def pure[A](a: A): M[A]

  def flatMap[A, B](m: M[A])(g: A => M[B]): M[B]

  def map[A, B](m: M[A])(f: A => B): M[B] = flatMap(m)(f andThen pure)

  def tailRecM[A, B](a: A)(f: A => M[Either[A, B]]): M[B]


object MonadSyntax:
  type Id[X] = X
  
  given Monad[Id] with

    def pure[A](a: A): Id[A] = a

    def flatMap[A, B](a: Id[A])(g: A => Id[B]): Id[B] = g(a)

    def tailRecM[A, B](a: A)(f: A => Id[Either[A, B]]): Id[B] =
      f(a) match {
        case Left(a0) => tailRecM[A,B](a0)(f)
        case Right(b) => b
      }