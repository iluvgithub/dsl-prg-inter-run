package com.myway.taglessfinal.bank.dsl

final case class AccountId(name: String)
final case class Account(id: AccountId, amount: Double)

trait Banking[F[_]]:
  def readAccount(id: AccountId): F[Account]

  def createAccount(id: AccountId): F[Unit]

  def setAccount(account: AccountId, newAmount: Double): F[Unit]

  def listAllAccounts: F[List[Account]]

enum BankError(message: String) extends RuntimeException(message):
  case AccountNotFound(id: AccountId)
      extends BankError(s"Account '${id.name}' was not found")
  case CannotAskNegativeTransfer(from: AccountId, to: AccountId)
      extends BankError(s"Cannot set a negative transfer from '${from.name}' to '${to.name}'")
  case CannotSetNegativeAccount(id: AccountId, amount: Double)
      extends BankError(s"Cannot set a negative balance for '${id.name}' for amount:$amount")
  case AlreadyExistingAccount(id: AccountId)
      extends BankError(s"Account '${id.name}' already exists")
