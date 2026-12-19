package com.myway.taglessfinal.bank.interpreter.httpserver.client

import cats.effect.{ IO, Ref }
import com.myway.taglessfinal.bank.dsl.{ Account, AccountId }
import com.myway.taglessfinal.bank.interpreter.httpserver.server.BankingEndpoints.given
import munit.CatsEffectSuite
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.implicits.*
import org.http4s.{ HttpRoutes, Method, Response, Status }
import org.scalatest.matchers.should.Matchers

class TestHttpClientBanking extends CatsEffectSuite with Matchers:
  test("implements Banking operations through an http4s client"):
    val alice        = AccountId("alice")
    val aliceAccount = Account(alice, 42.5)
    val accounts     = aliceAccount :: Account(AccountId("bob"), 7.0) :: Nil

    for
      requests <- Ref.of[IO, List[String]](List.empty)
      mockRoutes = HttpRoutes.of[IO] { request =>
        val query       = request.uri.query.renderString
        val querySuffix = if query.isEmpty then "" else s"?$query"
        val recorded    = s"${request.method.name} ${request.uri.path.renderString}$querySuffix"

        requests.update(_ :+ recorded) *> ((request.method, request.uri.path.renderString) match
          case (Method.GET, "/accounts") =>
            IO.pure(Response[IO](status = Status.Ok).withEntity(accounts))
          case (Method.GET, "/accounts/alice") =>
            IO.pure(Response[IO](status = Status.Ok).withEntity(aliceAccount))
          case (Method.PUT, "/accounts/alice") =>
            IO.pure(Response[IO](status = Status.NoContent))
          case (Method.POST, "/accounts/alice") =>
            IO.pure(Response[IO](status = Status.NoContent))
          case _ => IO.pure(Response[IO](status = Status.NotFound))
        )
      }
      client: Client[IO] = Client.fromHttpApp(mockRoutes.orNotFound)
      banking            = new HttpClientBanking[IO](client, uri"http://bank.test")
      found    <- banking.readAccount(alice)
      _        <- banking.createAccount(alice)
      _        <- banking.setAccount(alice, 12.5)
      all      <- banking.listAllAccounts
      observed <- requests.get
    yield
      found shouldBe aliceAccount
      all shouldBe accounts
      observed shouldBe List(
        "GET /accounts/alice",
        "PUT /accounts/alice",
        "POST /accounts/alice?newAmount=12.5",
        "GET /accounts",
      )
