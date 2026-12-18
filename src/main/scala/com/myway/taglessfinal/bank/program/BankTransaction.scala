package com.myway.taglessfinal.bank.program

import cats.Monad
import cats.arrow.FunctionK
import cats.syntax.all.*
import cats.effect.{ IO, IOApp, Ref }
import cats.effect.std.Console
import com.myway.taglessfinal.bank.dsl.{ Account, AccountId, Banking }
import com.myway.taglessfinal.bank.interpreter.memory.{ LogBanking, MemoryBanking }

object BankTransaction extends IOApp.Simple:

  def transaction[F[_]: Monad](banking: Banking[F])(
    from: AccountId,
    to: AccountId,
    amount: Double,
  ): F[Unit] =
    for
      fromAccount <- banking.readAccount(from)
      toAccount   <- banking.readAccount(to)
      _           <- banking.setAccount(from, fromAccount.amount - amount)
      _           <- banking.setAccount(to, toAccount.amount + amount)
    yield ()

  override def run: IO[Unit] =
    val alice                            = AccountId("alice")
    val bob                              = AccountId("bob")
    val writeLog: IO[String] => IO[Unit] = _.flatMap(IO.println)
    for
      accounts <- Ref.of[IO, Map[AccountId, Double]](Map(alice -> 100.0, bob -> 0.0))
      banking = LogBanking(MemoryBanking[IO](accounts))(
        writeLog,
        FunctionK.id[IO],
      )
      _   <- transaction(banking)(alice, bob, 10.0)
      all <- banking.listAllAccounts
      _ <-
        all.traverse(account => IO.println(s"account:[${account.id.name}]\t-> ${account.amount}"))
    yield ()
