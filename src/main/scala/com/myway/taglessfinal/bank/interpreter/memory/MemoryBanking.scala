package com.myway.taglessfinal.bank.interpreter.memory

import cats.effect.Ref
import cats.syntax.all.*
import cats.{Monad, MonadError}
import com.myway.taglessfinal.bank.dsl.BankError.*
import com.myway.taglessfinal.bank.dsl.{Account, AccountId, Banking}

final case class MemoryBanking[F[_]](refAccounts: Ref[F, Map[AccountId, Double]])(using
                                                                                  F: MonadError[F, Throwable],
) extends Banking[F]:

  override def readAccount(id: AccountId): F[Account] =
    for
      balanceMap <- refAccounts.get
      account <- F.fromOption(balanceMap.get(id), AccountNotFound(id))
    yield Account(id, account)

  override def createAccount(id: AccountId): F[Unit] = {
    for
      doNotExist <- refAccounts.modify { balanceMap =>
        if balanceMap.contains(id)
        then (balanceMap, false)
        else (balanceMap.updated(id, 0.0), true)
      }
      _ <- if (doNotExist) F.unit else F.raiseError(AlreadyExistingAccount(id))
    yield ()
  }

  override def setAccount(account: AccountId, newAmount: Double): F[Unit] =
    if newAmount < 0 then F.raiseError(CannotSetNegativeAccount(account))
    else
      for
        updated <- refAccounts.modify { balances =>
          if balances.contains(account)
          then (balances.updated(account, newAmount), true)
          else (balances, false)
        }
        _ <- if updated then F.unit else F.raiseError(AccountNotFound(account))
      yield ()

  override def listAllAccounts: F[List[Account]] =
    for
      balanceMap <- refAccounts.get
      list = balanceMap.toList.map(Account(_, _))
    yield list
