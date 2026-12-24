package com.myway.taglessfinal.bank.program

import cats.arrow.FunctionK
import cats.effect.{ IO, IOApp, Ref }
import cats.syntax.all.*
import cats.{ Monad, MonadError }
import com.myway.taglessfinal.bank.dsl.BankError.{
  CannotAskNegativeTransfer,
  CannotSetNegativeAccount,
}
import com.myway.taglessfinal.bank.dsl.{ Account, AccountId, Banking }
import com.myway.taglessfinal.bank.interpreter.memory.MemoryBanking
import com.myway.taglessfinal.bank.program.BankTransaction.decorateWithLogging

object BankTransaction:

  def isAmountValid[F[_]](account: AccountId, newAmount: Double)(using
    F: MonadError[F, Throwable],
  ): F[Unit] =
    if newAmount < 0
    then F.raiseError(CannotSetNegativeAccount(account, newAmount))
    else F.pure(())

  def setSecureAccount[F[_]: Monad](banking: Banking[F])(
    account: AccountId,
    newAmount: Double,
  )(using F: MonadError[F, Throwable]): F[Unit] =
    for
      _ <- isAmountValid(account, newAmount)
      _ <- banking.setAccount(account, newAmount)
    yield ()

  def transaction[F[_]: Monad](banking: Banking[F])(
    from: AccountId,
    to: AccountId,
    amount: Double,
  )(using F: MonadError[F, Throwable]): F[Unit] = {
    if (amount < 0) F.raiseError(CannotAskNegativeTransfer(from, to))
    else
      for
        fromAccount <- banking.readAccount(from)
        toAccount   <- banking.readAccount(to)
        _           <- setSecureAccount(banking)(from, fromAccount.amount - amount)
        _           <- setSecureAccount(banking)(to, toAccount.amount + amount)
      yield ()
  }

  def decorateWithLogging[F[_], G[_]](banking: Banking[F])(
    writeLog0: String => G[Unit],
    lift: FunctionK[F, G],
  )(using G: Monad[G]): Banking[G] = new Banking[G]:

    private val writeLog: G[String] => G[Unit] = _.flatMap(writeLog0)

    override def readAccount(id: AccountId): G[Account] =
      log(banking.readAccount(id))(account =>
        s"have read account=${account.id}->${account.amount}",
      )

    override def createAccount(id: AccountId): G[Unit] =
      log(banking.createAccount(id))(_ => s"create id=${id.name}")

    override def setAccount(account: AccountId, newAmount: Double): G[Unit] =
      log(banking.setAccount(account, newAmount))(_ =>
        s"set id=${account.name} amount=$newAmount",
      )

    private def log[A](effect: F[A])(message: A => String): G[A] =
      lift(effect).flatTap(result => writeLog(G.pure(message(result))))

    override def listAllAccounts: G[List[Account]] =
      log(banking.listAllAccounts)(accounts => s"list all accounts, size=${accounts.size}")

object BankTransactionMain extends IOApp.Simple:
  override def run: IO[Unit] =
    val alice = AccountId("alice")
    val bob   = AccountId("bob")

    for
      accounts <- Ref.of[IO, Map[AccountId, Double]](Map(alice -> 100.0, bob -> 0.0))
      banking = decorateWithLogging(MemoryBanking[IO](accounts))(
        IO.println,
        FunctionK.id[IO],
      )
      _   <- BankTransaction.transaction(banking)(alice, bob, 10.0)
      all <- banking.listAllAccounts
      _ <-
        all.traverse(account => IO.println(s"account:[${account.id.name}]\t-> ${account.amount}"))
    yield ()
