package com.myway.taglessfinal.bank.interpreter.httpserver.server

import cats.effect.Async
import cats.syntax.all.*
import com.myway.taglessfinal.bank.dsl.{ AccountId, Banking }
import com.myway.taglessfinal.bank.interpreter.httpserver.BankingEndpoints
import org.http4s.{ HttpApp, HttpRoutes }
import sttp.capabilities.fs2.Fs2Streams
import sttp.tapir.server.ServerEndpoint
import sttp.tapir.server.http4s.Http4sServerInterpreter
import sttp.tapir.swagger.bundle.SwaggerInterpreter

final class BankingHttpServer[F[_]: Async](banking: Banking[F]):
  private val interpreter = Http4sServerInterpreter[F]()

  private val bankingEndpoints: List[ServerEndpoint[Fs2Streams[F], F]] = List(
    BankingEndpoints.readAccount.serverLogicSuccess { id =>
      banking.readAccount(AccountId(id))
    },
    BankingEndpoints.createAccount.serverLogicSuccess { id =>
      banking.createAccount(AccountId(id))
    },
    BankingEndpoints.setAccount.serverLogicSuccess { case (id, amount) =>
      banking.setAccount(AccountId(id), amount)
    },
    BankingEndpoints.listAllAccounts.serverLogicSuccess { _ =>
      banking.listAllAccounts
    },
  )

  private val swaggerEndpoints =
    SwaggerInterpreter().fromEndpoints[F](BankingEndpoints.all, "Banking API", "1.0")

  val routes: HttpRoutes[F] =
    interpreter.toRoutes(bankingEndpoints) <+> interpreter.toRoutes(swaggerEndpoints)

  val httpApp: HttpApp[F] = routes.orNotFound
