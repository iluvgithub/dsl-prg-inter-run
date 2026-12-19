package com.myway.taglessfinal.bank.interpreter.httpserver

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

  val readAccount =
    endpoint.get
      .in("accounts" / path[String]("id"))
      .out(jsonBody[Account])

  val createAccount =
    endpoint.put
      .in("accounts" / path[String]("id"))
      .out(emptyOutput)

  val setAccount =
    endpoint.post
      .in("accounts" / path[String]("id"))
      .in(query[Double]("newAmount"))
      .out(emptyOutput)

  val listAllAccounts =
    endpoint.get
      .in("accounts")
      .out(jsonBody[List[Account]])

  val all: List[AnyEndpoint] =
    List(readAccount, createAccount, setAccount, listAllAccounts)
