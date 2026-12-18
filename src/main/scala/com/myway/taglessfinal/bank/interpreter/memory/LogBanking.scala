package com.myway.taglessfinal.bank.interpreter.memory

import cats.Monad
import cats.data.WriterT
import cats.syntax.all.*
import com.myway.taglessfinal.bank.dsl.*

object LogBanking:

  type Logged[F[_], A] = WriterT[F, List[String], A]

  def apply[F[_]: Monad](banking: Banking[F]): Banking[[A] =>> Logged[F, A]] =
    new Banking[[A] =>> Logged[F, A]]:
      override def readAccount(id: AccountId): Logged[F, Account] =
        log(s"read id=${id.name}")(banking.readAccount(id))

      override def createAccount(id: AccountId): Logged[F, Unit] =
        log(s"create id=${id.name}")(banking.createAccount(id))

      override def setAccount(account: AccountId, newAmount: Double): Logged[F, Unit] =
        log(s"set id=${account.name} amount=$newAmount")(banking.setAccount(account, newAmount))

  private def log[F[_]: Monad, A](message: String)(effect: F[A]): Logged[F, A] =
    WriterT.tell[F, List[String]](List(message)) *> WriterT.liftF(effect)
