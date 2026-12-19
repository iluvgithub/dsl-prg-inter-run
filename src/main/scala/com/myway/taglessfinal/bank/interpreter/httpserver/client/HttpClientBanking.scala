package com.myway.taglessfinal.bank.interpreter.httpserver.client

import cats.effect.Async
import cats.syntax.all.*
import com.myway.taglessfinal.bank.dsl.{ Account, AccountId, Banking }
import com.myway.taglessfinal.bank.interpreter.httpserver.server.BankingEndpoints.given
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.{ Method, Request, Uri }

final class HttpClientBanking[F[_]: Async](client: Client[F], baseUri: Uri)
    extends Banking[F]:

  private def accountUri(id: AccountId): Uri =
    baseUri / "accounts" / id.name

  override def readAccount(id: AccountId): F[Account] =
    client.expect[Account](Request[F](method = Method.GET, uri = accountUri(id)))

  override def createAccount(id: AccountId): F[Unit] =
    execute(Request[F](method = Method.PUT, uri = accountUri(id)))

  override def setAccount(account: AccountId, newAmount: Double): F[Unit] =
    val uri = accountUri(account).withQueryParam("newAmount", newAmount.toString)
    execute(Request[F](method = Method.POST, uri = uri))

  override def listAllAccounts: F[List[Account]] =
    client.expect[List[Account]](Request[F](method = Method.GET, uri = baseUri / "accounts"))

  private def execute(request: Request[F]): F[Unit] =
    client.run(request).use { response =>
      if response.status.isSuccess then Async[F].unit
      else
        response.as[String].flatMap { body =>
          Async[F].raiseError(
            new RuntimeException(s"Banking request failed: ${response.status.code} $body"),
          )
        }
    }
