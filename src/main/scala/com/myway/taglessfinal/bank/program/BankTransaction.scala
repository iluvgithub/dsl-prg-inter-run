package com.myway.taglessfinal.bank.program

import cats.arrow.FunctionK
import cats.effect.{ IO, IOApp, Ref }
import cats.syntax.all.*
import cats.{ Monad, MonadError }
import com.myway.taglessfinal.bank.dsl.BankError.CannotSetNegativeAccount
import com.myway.taglessfinal.bank.dsl.{ AccountId, Banking }
import com.myway.taglessfinal.bank.interpreter.memory.{ LogBanking, MemoryBanking }

object BankTransaction:

  def isAmountValid[F[_]](account: AccountId, newAmount: Double)(using
    F: MonadError[F, Throwable],
  ): F[Unit] =
    if newAmount < 0
    then F.raiseError(CannotSetNegativeAccount(account))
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
  )(using F: MonadError[F, Throwable]): F[Unit] =
    for
      fromAccount <- banking.readAccount(from)
      toAccount   <- banking.readAccount(to)
      _           <- setSecureAccount(banking)(from, fromAccount.amount - amount)
      _           <- setSecureAccount(banking)(to, toAccount.amount + amount)
    yield ()

object BankTransactionMain extends IOApp.Simple:
  override def run: IO[Unit] =
    val alice = AccountId("alice")
    val bob   = AccountId("bob")

    for
      accounts <- Ref.of[IO, Map[AccountId, Double]](Map(alice -> 100.0, bob -> 0.0))
      banking = LogBanking(MemoryBanking[IO](accounts))(
        IO.println,
        FunctionK.id[IO],
      )
      _   <- BankTransaction.transaction(banking)(alice, bob, 10.0)
      all <- banking.listAllAccounts
      _ <-
        all.traverse(account => IO.println(s"account:[${account.id.name}]\t-> ${account.amount}"))
    yield ()
