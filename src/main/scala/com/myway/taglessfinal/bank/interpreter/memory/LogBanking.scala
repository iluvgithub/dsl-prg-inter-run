package com.myway.taglessfinal.bank.interpreter.memory

import cats.arrow.FunctionK
import cats.syntax.all.*
import cats.{ Functor, Monad }
import com.myway.taglessfinal.bank.dsl.*

object LogBanking:

  def apply[F[_]: Functor, G[_]](banking: Banking[F])(
    writeLog: G[String] => G[Unit],
    lift: FunctionK[F, G],
  )(using G: Monad[G]): Banking[G] =
    new Banking[G]:
      override def readAccount(id: AccountId): G[Account] =
        val out = banking.readAccount(id)
        log(out.map(x => s"have read account=${x.id}->${x.amount}"))(out)

      override def createAccount(id: AccountId): G[Unit] =
        val out = banking.createAccount(id)
        log(out.map(_ => s"create id=${id.name}"))(out)

      override def setAccount(account: AccountId, newAmount: Double): G[Unit] =
        val out: F[Unit] = banking.setAccount(account, newAmount)
        log(out.map(_ => s"set id=${account.name} amount=$newAmount"))(out)

      private def log[A](message: F[String])(effect: F[A]): G[A] =
        writeLog(lift(message)) *> lift(effect)

      override def listAllAccounts: G[List[Account]] =
        val out: F[List[Account]] = banking.listAllAccounts
        val ms: F[String]         = out.map(l => s"list all accounts, size=${l.size}")
        log(ms)(out)
