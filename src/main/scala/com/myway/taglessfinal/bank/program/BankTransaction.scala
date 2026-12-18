package com.myway.taglessfinal.bank.program

import cats.Monad
import cats.syntax.all.*
import com.myway.taglessfinal.bank.dsl.{AccountId, Banking}

object BankTransaction:

  def transaction[F[_] : Monad](banking: Banking[F])(from: AccountId, to: AccountId, amount: Double): F[Unit] = for {
    fromAccount <- banking.readAccount(from)
    toAccount <- banking.readAccount(to)
    _ <- banking.setAccount(from, fromAccount.amount - amount)
    _ <- banking.setAccount(to, toAccount.amount + amount)
  } yield ()
