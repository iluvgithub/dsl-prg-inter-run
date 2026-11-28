package alacarte.claude.telefile

import alacarte.claude.util.{ *, given }

// ---------------------------------------------------------------------------
// Teletype
enum Teletype[A]:
  case GetChar(k: Char => A)
  case PutChar(c: Char, k: A)

given Functor[Teletype] with
  def map[A, B](t: Teletype[A])(f: A => B): Teletype[B] = t match
    case Teletype.GetChar(k)    => Teletype.GetChar(c => f(k(c)))
    case Teletype.PutChar(c, k) => Teletype.PutChar(c, f(k))

def getChar[F[_]](using Teletype :<: F): Free[F, Char] =
  injectT[Teletype, F, Char](Teletype.GetChar(c => Pure(c)))

def putChar[F[_]](c: Char)(using Teletype :<: F): Free[F, Unit] =
  injectT[Teletype, F, Unit](Teletype.PutChar(c, Pure(())))

// ---------------------------------------------------------------------------
// FileSystem
enum FileSystem[A]:
  case ReadFile(path: String, k: String => A)
  case WriteFile(path: String, contents: String, k: A)

given Functor[FileSystem] with
  def map[A, B](t: FileSystem[A])(f: A => B): FileSystem[B] = t match
    case FileSystem.ReadFile(p, k)     => FileSystem.ReadFile(p, s => f(k(s)))
    case FileSystem.WriteFile(p, c, k) => FileSystem.WriteFile(p, c, f(k))

def readFile[F[_]](path: String)(using FileSystem :<: F): Free[F, String] =
  injectT[FileSystem, F, String](FileSystem.ReadFile(path, s => Pure(s)))

def writeFile[F[_]](path: String, contents: String)(using FileSystem :<: F): Free[F, Unit] =
  injectT[FileSystem, F, Unit](FileSystem.WriteFile(path, contents, Pure(())))

def mapMUnit[F[_], A](xs: List[A])(f: A => Free[F, Unit])(using Functor[F]): Free[F, Unit] =
  xs.foldRight(Pure[F, Unit](()): Free[F, Unit])((a, acc) => f(a).flatMap(_ => acc))

def cat[F[_]](path: String)(using Teletype :<: F, FileSystem :<: F, Functor[F]): Free[F, Unit] =
  for
    contents <- readFile[F](path)
    _        <- mapMUnit[F, Char](contents.toList)(c => putChar[F](c))
  yield ()

// ---------------------------------------------------------------------------
// Executing terms in IO (modelled here as a thunk () => A)
// ---------------------------------------------------------------------------

trait Exec[F[_]]:
  def execAlgebra[A](f: F[() => A]): () => A

given Exec[Teletype] with
  def execAlgebra[A](t: Teletype[() => A]): () => A = t match
    case Teletype.GetChar(k) => () => k(scala.io.StdIn.readChar())()
    case Teletype.PutChar(c, k) => () => {
        print(c); k()
      }

given Exec[FileSystem] with
  def execAlgebra[A](t: FileSystem[() => A]): () => A = t match
    case FileSystem.ReadFile(p, k) =>
      () => k(java.nio.file.Files.readString(java.nio.file.Path.of(p)))()
    case FileSystem.WriteFile(p, c, k) =>
      () => {
        java.nio.file.Files.writeString(java.nio.file.Path.of(p), c); k()
      }

given execSum[F[_], G[_]](using ef: Exec[F], eg: Exec[G]): Exec[F :+: G] with
  def execAlgebra[A](x: Sum[F, G, () => A]): () => A = x match
    case Sum.Inl(l) => ef.execAlgebra(l)
    case Sum.Inr(r) => eg.execAlgebra(r)

def exec[F[_], A](t: Free[F, A])(using Functor[F], Exec[F]): () => A =
  Free.foldTerm[F, A, () => A](a => () => a, summon[Exec[F]].execAlgebra)(t)

@main def demoTeleFile(): Unit =
  // Teletype / FileSystem (uncomment to try; needs a file foo.txt)
  exec(cat[Teletype :+: FileSystem]("src/main/resources/alacarte.txt"))()
