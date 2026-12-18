package com.myway.taglessfinal.bank.interpreter.memory

import cats.Monad
import cats.arrow.FunctionK
import cats.syntax.all.*
import com.myway.taglessfinal.bank.dsl.*

object LogBanking:

  def apply[F[_], G[_]](banking: Banking[F])(
      writeLog: String => G[Unit],
      lift: FunctionK[F, G]
  )(using G: Monad[G]): Banking[G] =
    new Banking[G]:
      override def readAccount(id: AccountId): G[Account] =
        log(s"read id=${id.name}")(banking.readAccount(id))

      override def createAccount(id: AccountId): G[Unit] =
        log(s"create id=${id.name}")(banking.createAccount(id))

      override def setAccount(account: AccountId, newAmount: Double): G[Unit] =
        log(s"set id=${account.name} amount=$newAmount")(
          banking.setAccount(account, newAmount)
        )

      private def log[A](message: String)(effect: F[A]): G[A] =
        writeLog(message) *> lift(effect)
