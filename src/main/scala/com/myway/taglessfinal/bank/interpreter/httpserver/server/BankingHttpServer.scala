package com.myway.taglessfinal.bank.interpreter.httpserver.server

import cats.arrow.FunctionK
import cats.effect.{ Async, IO, IOApp, Ref }
import cats.syntax.all.*
import com.comcast.ip4s.{ Host, Port }
import com.myway.taglessfinal.bank.dsl.{ AccountId, Banking }
import com.myway.taglessfinal.bank.interpreter.memory.MemoryBanking
import com.myway.taglessfinal.bank.program.BankTransaction.decorateWithLogging
import org.http4s.ember.server.EmberServerBuilder
import org.http4s.{ HttpApp, HttpRoutes }
import pureconfig.ConfigReader
import pureconfig.module.yaml.YamlConfigSource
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

object BankingHttpServer extends IOApp.Simple:
  private final case class ServerConfig(host: String, port: Int)

  private given ConfigReader[ServerConfig] =
    ConfigReader.forProduct2("host", "port")(ServerConfig.apply)

  private def loadConfig: IO[ServerConfig] =
    IO.blocking {
      val source = scala.io.Source.fromResource("config/app.yml")
      try source.mkString
      finally source.close()
    }.flatMap { yaml =>
      IO.fromEither(
        YamlConfigSource
          .string(yaml)
          .at("server")
          .load[ServerConfig]
          .leftMap(errors => new IllegalArgumentException(errors.toString)),
      )
    }

  override def run: IO[Unit] =
    for
      config <- loadConfig
      host <- IO.fromOption(Host.fromString(config.host))(
        new IllegalArgumentException(s"Invalid server host: ${config.host}"),
      )
      port <- IO.fromOption(Port.fromInt(config.port))(
        new IllegalArgumentException(s"Invalid server port: ${config.port}"),
      )
      accounts <- Ref.of[IO, Map[AccountId, Double]](Map.empty)
      banking = decorateWithLogging[IO, IO](MemoryBanking[IO](accounts))(
        IO.println,
        FunctionK.id[IO],
      )
      server = new BankingHttpServer[IO](banking)
      _ <- EmberServerBuilder.default[IO]
        .withHost(host)
        .withPort(port)
        .withHttpApp(server.httpApp)
        .build
        .use { _ =>
          IO.println(
            s"Banking HTTP server is up and running on port ${config.port}. " +
              s"Swagger UI: http://localhost:${config.port}/docs",
          ) *>
            IO.never
        }
    yield ()
