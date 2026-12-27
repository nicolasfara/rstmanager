package io.github.nicolasfara.rstmanager.planning.service

import java.time.{ Instant, ZonedDateTime }

import io.github.nicolasfara.rstmanager.hr.domain.*
import io.github.nicolasfara.rstmanager.hr.domain.calendar.CompanyCalendar
import io.github.nicolasfara.rstmanager.planning.*
import io.github.nicolasfara.rstmanager.planning.PlanningService.{ Command, Notification }
import io.github.nicolasfara.rstmanager.planning.events.PlanningEvent
import io.github.nicolasfara.rstmanager.service.registry.{ EntityCommands, StreamReader }
import io.github.nicolasfara.rstmanager.time.DateTimes.*
import io.github.nicolasfara.rstmanager.work.domain.order.*

import cats.data.NonEmptyChain
import cats.effect.{ IO, IOApp, Resource }
import edomata.backend.Backend
import edomata.backend.eventsourcing.{ AggregateState, Backend as EventSourcedBackend }
import edomata.core.{ CommandMessage, DomainService }
import edomata.skunk.{ BackendCodec, CirceCodec, SkunkDriver }
import org.typelevel.log4cats.slf4j.Slf4jLogger
import skunk.Session

/**
 * Cats-effect backend for the planning service, following the edomata event-sourcing examples.
 *
 * The backend persists planning events in a Postgres journal (schema `planning`) through skunk, keeps snapshots in memory, and exposes the outbox
 * where [[PlanningService.Notification]] values are stored for downstream consumers.
 */
object PlanningApp:
  import PlanningCodecs.given

  given BackendCodec[PlanningEvent] = CirceCodec.jsonb
  given BackendCodec[Notification] = CirceCodec.jsonb

  /** Address of the singleton planning aggregate: planning attempts are serialized on this stream. */
  val planningAddress: String = "production-planning"

  /** The event-sourced planning backend plus a cached reader of the planning stream, which every recalculation and every board view reads. */
  final case class PlanningBackend(
      entity: EventSourcedBackend[IO, Planning, PlanningEvent, PlanningError, Notification],
      reader: StreamReader[Planning, PlanningEvent, PlanningError],
  ):
    /** The current state of the singleton planning aggregate. */
    def current: IO[AggregateState[Planning, PlanningEvent, PlanningError]] = reader.get(planningAddress)

    /** The planning service, compiled once. */
    lazy val service: DomainService[IO, CommandMessage[Command], PlanningError] = entity.compile(PlanningService[IO])

  /** Builds the event-sourced planning backend on top of a skunk session pool. */
  def backend(pool: Resource[IO, Session[IO]]): Resource[IO, PlanningBackend] =
    for
      entity <- Backend
        .builder(PlanningService)
        .use(SkunkDriver("planning", pool))
        .inMemSnapshot(1)
        .withRetryConfig(retryInitialDelay = EntityCommands.retryInitialDelay)
        .build
      reader <- Resource.eval(StreamReader[Planning, PlanningEvent, PlanningError]("planning", pool, 1))
    yield PlanningBackend(entity, reader)

  /** Sends one `ComputePlan` command under a fresh command id; see [[computePlanWithCommandId]]. */
  def computePlan(
      backend: PlanningBackend,
      now: ZonedDateTime,
      request: PlanningRequest,
      orders: List[Order],
      employees: List[Employee],
      calendar: CompanyCalendar,
  ): IO[Either[NonEmptyChain[PlanningError], String]] =
    IO.randomUUID.flatMap(commandId => computePlanWithCommandId(backend, commandId.toString, now, request, orders, employees, calendar))

  /**
   * Sends one `ComputePlan` command with a caller-provided command id, useful for idempotent outbox-driven retries. The command is stamped with
   * `now`, which the domain stamps the outcome with: it comes from the [[PlanningClock]], like every time the planning reads.
   */
  def computePlanWithCommandId(
      backend: PlanningBackend,
      commandId: String,
      now: ZonedDateTime,
      request: PlanningRequest,
      orders: List[Order],
      employees: List[Employee],
      calendar: CompanyCalendar,
  ): IO[Either[NonEmptyChain[PlanningError], String]] =
    backend
      .service(
        CommandMessage(commandId, Instant.ofEpochMilli(now.epochMilli).nn, planningAddress, Command.ComputePlan(request, orders, employees, calendar)),
      )
      .map(_.map(_ => commandId))
end PlanningApp

/**
 * Runnable HTTP service wiring the planning service to Postgres.
 *
 * Start a database with: `docker run --rm -p 5432:5432 -e POSTGRES_PASSWORD=postgres postgres:16`, then run `sbt service/run`. Swagger UI is exposed
 * at `/docs` and the OpenAPI document at `/docs/docs.yaml`.
 */
object Main extends IOApp.Simple:
  private val logger = Slf4jLogger.getLogger[IO]

  def run: IO[Unit] =
    for
      config <- PlanningServerConfig.load
      _ <- PlanningHttpServer.resource(config).use { _ =>
        logger.info(s"RST Manager planning API listening on ${config.http.baseUrl}; Swagger UI: ${config.http.baseUrl}/docs") >> IO.never
      }
    yield ()
