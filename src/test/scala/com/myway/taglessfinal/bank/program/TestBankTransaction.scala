package com.myway.taglessfinal.bank.program

import cats.arrow.FunctionK
import cats.data.WriterT
import cats.effect.{ IO, Ref }
import com.myway.taglessfinal.bank.dsl.*
import com.myway.taglessfinal.bank.dsl.BankError.{
  CannotAskNegativeTransfer,
  CannotSetNegativeAccount,
}
import com.myway.taglessfinal.bank.interpreter.memory.MemoryBanking
import com.myway.taglessfinal.bank.program.BankTransaction.decorateWithLogging
import munit.CatsEffectSuite
import org.scalatest.matchers.should.Matchers

class TestBankTransaction extends CatsEffectSuite with Matchers:

  val alice = AccountId("alice")
  val bob   = AccountId("bob")

  test("transfers money between accounts, success"):
    for
      accounts <- Ref.of[IO, Map[AccountId, Double]](Map(alice -> 100.0, bob -> 0.0))
      banking = new MemoryBanking[IO](accounts)
      _            <- BankTransaction.transaction(banking)(alice, bob, 10)
      aliceAccount <- banking.readAccount(alice)
      bobAccount   <- banking.readAccount(bob)
    yield
      aliceAccount.amount shouldBe 90.0
      bobAccount.amount shouldBe 10.0

  test("transfers money between accounts, success, twice"):
    for
      accounts <- Ref.of[IO, Map[AccountId, Double]](Map(alice -> 100.0, bob -> 0.0))
      banking = new MemoryBanking[IO](accounts)
      _            <- BankTransaction.transaction(banking)(alice, bob, 5)
      _            <- BankTransaction.transaction(banking)(alice, bob, 5)
      aliceAccount <- banking.readAccount(alice)
      bobAccount   <- banking.readAccount(bob)
    yield
      aliceAccount.amount shouldBe 90.0
      bobAccount.amount shouldBe 10.0

  test("transfers money between accounts, failure due to negative amount"):
    for
      accounts <- Ref.of[IO, Map[AccountId, Double]](Map(alice -> 100.0, bob -> 0.0))
      banking = new MemoryBanking[IO](accounts)
      e <- BankTransaction.transaction(banking)(alice, bob, -10).attempt
    yield e shouldBe Left(CannotAskNegativeTransfer(alice, bob))

  test("transfers money between accounts, failure due to insufficient funds"):
    for
      accounts <- Ref.of[IO, Map[AccountId, Double]](Map(alice -> 100.0, bob -> 0.0))
      banking = new MemoryBanking[IO](accounts)
      e <- BankTransaction.transaction(banking)(alice, bob, 110).attempt
    yield e shouldBe Left(CannotSetNegativeAccount(alice, -10))

  test("list all accounts"):
    for
      accounts <- Ref.of[IO, Map[AccountId, Double]](Map(alice -> 100.0, bob -> 0.0))
      banking = new MemoryBanking[IO](accounts)
      all <- banking.listAllAccounts
    yield all shouldBe List(
      Account(AccountId("alice"), 100.0),
      Account(AccountId("bob"), 0.0),
    )

  test("transfers money between accounts, success with logs"):
    type Result[A] = WriterT[IO, List[String], A] // equivalent to IO[(List[String],A)]

    for
      accounts <- Ref.of[IO, Map[AccountId, Double]](Map(alice -> 100.0, bob -> 0.0))
      lift = new FunctionK[IO, Result]:
        override def apply[A](effect: IO[A]): Result[A] = WriterT.liftF(effect)
      banking = decorateWithLogging(new MemoryBanking[IO](accounts))(
        message => WriterT.tell[IO, List[String]](List(message)),
        lift,
      )
      result: Result[(Account, Account)] =
        for
          _            <- BankTransaction.transaction(banking)(alice, bob, 10)
          aliceAccount <- banking.readAccount(alice)
          bobAccount   <- banking.readAccount(bob)
        yield (aliceAccount, bobAccount)
      outcome <- result.run
    yield
      val (logs, (aliceAccount, bobAccount)) = outcome
      logs shouldBe List(
        "have read account=AccountId(alice)->100.0",
        "have read account=AccountId(bob)->0.0",
        "set id=alice amount=90.0",
        "set id=bob amount=10.0",
        "have read account=AccountId(alice)->90.0",
        "have read account=AccountId(bob)->10.0",
      )
      aliceAccount.amount shouldBe 90.0
      bobAccount.amount shouldBe 10.0
