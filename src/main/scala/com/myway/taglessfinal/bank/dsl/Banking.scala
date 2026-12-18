package com.myway.taglessfinal.bank.dsl

final case class AccountId(name: String)
final case class Account(name: AccountId, amount: Double)

trait Banking[F[_]]:
  def readAccount(id: AccountId): F[Account]

  def createAccount(id: AccountId): F[Unit]

  def setAccount(account: AccountId, newAmount: Double): F[Unit]
  
  def listAllAccounts:F[List[Account]]

enum BankError(message: String) extends RuntimeException(message):
  case AccountNotFound(id: AccountId)
      extends BankError(s"Account '${id.name}' was not found")
  case CannotSetNegativeAccount(id: AccountId)
      extends BankError(s"Cannot set a negative balance for '${id.name}'")
  case AlreadyExistingAccount(id: AccountId)
      extends BankError(s"Account '${id.name}' already exists")
