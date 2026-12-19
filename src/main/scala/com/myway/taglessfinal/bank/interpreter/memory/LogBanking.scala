package com.myway.taglessfinal.bank.interpreter.memory

import cats.Monad
import cats.arrow.FunctionK
import cats.syntax.all.*
import com.myway.taglessfinal.bank.dsl.*

object LogBanking:

  def apply[F[_], G[_]](banking: Banking[F])(
    writeLog0: String => G[Unit],
    lift: FunctionK[F, G],
  )(using G: Monad[G]): Banking[G] =
    new Banking[G]:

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
