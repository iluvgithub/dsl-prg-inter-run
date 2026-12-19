package com.myway.taglessfinal.bank.interpreter.httpserver.server

import com.myway.taglessfinal.bank.dsl.{ Account, AccountId }
import io.circe.{ Decoder, Encoder }
import sttp.tapir.*
import sttp.tapir.json.circe.*

object BankingEndpoints:
  given Schema[AccountId] = Schema.derived
  given Schema[Account]   = Schema.derived

  given Encoder[AccountId] = Encoder.forProduct1("name")(_.name)
  given Decoder[AccountId] = Decoder.forProduct1("name")(AccountId.apply)
  given Encoder[Account] = Encoder.forProduct2("id", "amount")(account =>
    (account.id, account.amount),
  )
  given Decoder[Account] = Decoder.forProduct2("id", "amount")(Account.apply)

  val readAccount: Endpoint[Unit, String, Unit, Account, Any] =
    endpoint.get
      .name("readAccount")
      .description("Read an account by its identifier")
      .in("accounts" / path[String]("id"))
      .out(jsonBody[Account])

  val createAccount: Endpoint[Unit, String, Unit, Unit, Any] =
    endpoint.put
      .name("createAccount")
      .description("Create an account with an initial balance of zero")
      .in("accounts" / path[String]("id"))
      .out(emptyOutput)

  val setAccount: Endpoint[Unit, (String, Double), Unit, Unit, Any] =
    endpoint.post
      .name("setAccount")
      .description("Set the balance of an existing account")
      .in("accounts" / path[String]("id"))
      .in(query[Double]("newAmount"))
      .out(emptyOutput)

  val listAllAccounts: Endpoint[Unit, Unit, Unit, List[Account], Any] =
    endpoint.get
      .name("listAllAccounts")
      .description("List all accounts")
      .in("accounts")
      .out(jsonBody[List[Account]])

  val all: List[AnyEndpoint] =
    List(readAccount, createAccount, setAccount, listAllAccounts)
