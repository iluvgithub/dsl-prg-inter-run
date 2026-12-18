package com.myway.taglessfinal.bank.interpreter.memory

import cats.arrow.FunctionK
import cats.syntax.all.*
import cats.{Functor, Monad}
import com.myway.taglessfinal.bank.dsl.*

object LogBanking:

  def apply[F[_]: Functor, G[_] ](banking: Banking[F])(
    writeLog: String => G[Unit],
    lift: FunctionK[F, G],
  )(using G: Monad[G]): Banking[G] =
    new Banking[G]:
      override def readAccount(id: AccountId): G[Account] =
        log(s"read id=${id.name}")(banking.readAccount(id))

      override def createAccount(id: AccountId): G[Unit] =
        log(s"create id=${id.name}")(banking.createAccount(id))

      override def setAccount(account: AccountId, newAmount: Double): G[Unit] =
        log(s"set id=${account.name} amount=$newAmount")(
          banking.setAccount(account, newAmount),
        )

      private def log[A](message: String)(effect: F[A]): G[A] =
        writeLog(message) *> lift(effect)

      override def listAllAccounts: G[List[Account]] =
        val out: F[List[Account]] = banking.listAllAccounts
        val ms: F[String] = out.map(_.size.toString)
        log(s"list all accounts ")(out)


