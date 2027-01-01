package io.github.nicolasfara.rstmanager.planning.service

import java.time.ZonedDateTime
import java.util.UUID

import io.github.nicolasfara.rstmanager.planning.{ OrderFeasibilityService, OrderSimulationService, PlanningError }
import io.github.nicolasfara.rstmanager.planning.OrderSimulationService.SimulationDemand
import io.github.nicolasfara.rstmanager.planning.service.PlanningApiDtos.*
import io.github.nicolasfara.rstmanager.planning.service.PlanningApiDtos.given
import io.github.nicolasfara.rstmanager.service.auth.Role
import io.github.nicolasfara.rstmanager.service.http.{ ApiError, ApiSecurity, Secured }
import io.github.nicolasfara.rstmanager.service.http.ApiError.ApiFailure
import io.github.nicolasfara.rstmanager.warehouse.service.MaterialApp
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingId
import io.github.nicolasfara.rstmanager.work.domain.order.Order.InProgressOrder
import io.github.nicolasfara.rstmanager.work.domain.task.TaskDuration
import io.github.nicolasfara.rstmanager.work.service.{ ManufacturingApp, TaskApp }
import io.github.nicolasfara.rstmanager.work.service.OrderDtos.{ MaterialCatalog, OrderRequest, given }

import cats.data.{ NonEmptyChain, NonEmptyList }
import cats.effect.IO
import cats.syntax.all.*
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.json.circe.*
import sttp.tapir.server.ServerEndpoint

/** Tapir endpoint descriptions for the planning API. */
object PlanningEndpoints:
  val health: PublicEndpoint[Unit, Unit, HealthResponse, Any] =
    endpoint.get
      .in("api" / "v1" / "health")
      .tag("System")
      .summary("Check planning API health")
      .out(jsonBody[HealthResponse])

  val createPlanningAttempt: Secured.SecuredEndpoint[PlanningAttemptRequest, PlanningAttemptResponse] =
    Secured.base.post
      .in("planning" / "attempts")
      .tag("Planning")
      .summary("Compute and persist a production planning attempt from stored orders and employees")
      .in(jsonBody[PlanningAttemptRequest].example(PlanningAttemptRequest.example))
      .out(jsonBody[PlanningAttemptResponse])

  val currentPlanningAttempt: Secured.SecuredEndpoint[Unit, PlanningStateDto] =
    Secured.base.get
      .in("planning" / "attempts" / "current")
      .tag("Planning")
      .summary("Read the current production planning aggregate state")
      .out(jsonBody[PlanningStateDto])

  val simulateOrder: Secured.SecuredEndpoint[OrderSimulationRequest, OrderSimulationResponse] =
    Secured.base.post
      .in("planning" / "simulate")
      .tag("Planning")
      .summary("Estimate the first feasible completion date of a hypothetical order without persisting anything")
      .in(jsonBody[OrderSimulationRequest].example(OrderSimulationRequest.example))
      .out(jsonBody[OrderSimulationResponse])

  val checkOrder: Secured.SecuredEndpoint[OrderRequest, OrderFeasibilityResponse] =
    Secured.base.post
      .in("planning" / "orders" / "check")
      .tag("Planning")
      .summary("Check whether an order about to be created would be late, or delay existing orders, without persisting anything")
      .in(jsonBody[OrderRequest].example(OrderRequest.example))
      .out(jsonBody[OrderFeasibilityResponse])

  def all: List[AnyEndpoint] = List(health, createPlanningAttempt, currentPlanningAttempt, simulateOrder, checkOrder)
end PlanningEndpoints

/** HTTP server logic for the planning API. */
object PlanningRoutes:
  def serverEndpoints(
      backend: PlanningApp.PlanningBackend,
      gateway: PlanningEntityGateway,
      recalculator: PlanningRecalculator,
      freshness: PlanningFreshnessGuard,
      clock: PlanningClock,
      manufacturings: ManufacturingApp.Store,
      tasks: TaskApp.Store,
      materials: MaterialApp.Store,
      security: ApiSecurity,
  ): List[ServerEndpoint[Any, IO]] = List(
    PlanningEndpoints.health.serverLogicSuccess[IO](_ => IO.pure(HealthResponse("ok", "rstmanager-planning", "/docs"))),
    security.secure(PlanningEndpoints.createPlanningAttempt, Role.Operator)(createPlanningAttempt(backend, gateway, recalculator, clock)),
    // A plan computed on a previous day is re-anchored to today before it is shown (at most one daily attempt per day).
    security.secure(PlanningEndpoints.currentPlanningAttempt, Role.Viewer)(_ =>
      freshness.ensureFresh("board read") >> currentPlanningAttempt(backend),
    ),
    security.secure(PlanningEndpoints.simulateOrder, Role.Viewer)(simulateOrder(gateway, clock, manufacturings, tasks)),
    security.secure(PlanningEndpoints.checkOrder, Role.Operator)(checkOrder(gateway, clock, materials)),
  )

  private def createPlanningAttempt(
      backend: PlanningApp.PlanningBackend,
      gateway: PlanningEntityGateway,
      recalculator: PlanningRecalculator,
      clock: PlanningClock,
  )(request: PlanningAttemptRequest): IO[Either[ApiFailure, PlanningAttemptResponse]] =
    for
      now <- clock.now
      requestId <- IO.randomUUID
      response <- request.toDomain(now, requestId).toEither match
        case Left(errors) => IO.pure(validationFailure(errors).asLeft)
        case Right(input) => dispatchPlanningCommand(backend, gateway, recalculator, now, input)
    yield response

  /** Computes the attempt in the turn of the recalculations (see [[PlanningRecalculator.serialized]]), so it never races one of them. */
  private def dispatchPlanningCommand(
      backend: PlanningApp.PlanningBackend,
      gateway: PlanningEntityGateway,
      recalculator: PlanningRecalculator,
      now: ZonedDateTime,
      input: PlanningAttemptInput,
  ): IO[Either[ApiFailure, PlanningAttemptResponse]] =
    recalculator.serialized(
      gateway.snapshot(input.orderIds, input.employeeIds).flatMap {
        case Left(error) => IO.pure(entityLoadFailure(error).asLeft)
        case Right(snapshot) =>
          val planningRequest = input.toPlanningRequest(snapshot.orders.map(_.data.id))
          PlanningApp.computePlan(backend, now, planningRequest, snapshot.orders, snapshot.employees, snapshot.calendar).flatMap {
            case Left(errors) => IO.pure(commandRejected(errors).asLeft)
            case Right(commandId) => currentPlanningAttempt(backend).map(_.map(PlanningAttemptResponse(commandId, _)))
          }
      },
    )

  private def simulateOrder(
      gateway: PlanningEntityGateway,
      clock: PlanningClock,
      manufacturings: ManufacturingApp.Store,
      tasks: TaskApp.Store,
  )(request: OrderSimulationRequest): IO[Either[ApiFailure, OrderSimulationResponse]] =
    resolveDemand(manufacturings, tasks, request).flatMap {
      case Left(failure) => IO.pure(failure.asLeft)
      case Right(demand) =>
        gateway.snapshot(None, None).flatMap {
          case Left(error) => IO.pure(entityLoadFailure(error).asLeft)
          case Right(snapshot) =>
            clock.now.map { now =>
              OrderSimulationResponse
                .fromDomain(OrderSimulationService.simulate(now, snapshot.orders, snapshot.employees, snapshot.calendar, demand))
                .asRight
            }
        }
    }

  /**
   * Plans the order of the request with the open ones, as if it were created now; the material catalog is only needed to read the request. The
   * candidate's manufacturing ids are drawn here, as the reading of the request needs them.
   */
  private def checkOrder(
      gateway: PlanningEntityGateway,
      clock: PlanningClock,
      materials: MaterialApp.Store,
  )(request: OrderRequest): IO[Either[ApiFailure, OrderFeasibilityResponse]] =
    MaterialApp
      .findMany(materials, request.materialIds)
      .flatMap(found =>
        IO(
          request
            .toDomain(
              OrderFeasibilityService.candidateId.value,
              OrderFeasibilityService.candidateNumber,
              () => UUID.randomUUID().nn,
              MaterialCatalog(found),
            ),
        ),
      )
      .flatMap { checked =>
        checked.toEither match
          case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
          case Right((data, deadline)) =>
            gateway.snapshot(None, None).flatMap {
              case Left(error) => IO.pure(entityLoadFailure(error).asLeft)
              case Right(snapshot) =>
                clock.now.map { now =>
                  val candidate: InProgressOrder = InProgressOrder(data, deadline)
                  val result = OrderFeasibilityService.check(now, snapshot.orders, snapshot.employees, snapshot.calendar, candidate)
                  OrderFeasibilityResponse.fromDomain(deadline, result).asRight
                }
            }
      }

  /** Turns the request into a simulation demand, enforcing that exactly one of the two input modes is used. */
  private def resolveDemand(
      manufacturings: ManufacturingApp.Store,
      tasks: TaskApp.Store,
      request: OrderSimulationRequest,
  ): IO[Either[ApiFailure, SimulationDemand]] =
    (request.totalMinutes, request.manufacturingIds) match
      case (Some(minutes), None) =>
        IO.pure(
          TaskDuration
            .option(minutes)
            .filter(_ => minutes >= 1)
            .toRight(validationFailure(NonEmptyChain.one("totalMinutes: il lavoro da simulare deve durare almeno 1 minuto.")))
            .map(SimulationDemand.TotalDuration(_)),
        )
      case (None, Some(ids)) =>
        NonEmptyList.fromList(ids) match
          case None => IO.pure(validationFailure(NonEmptyChain.one("manufacturingIds: scegli almeno una lavorazione.")).asLeft)
          case Some(selection) => resolveManufacturings(manufacturings, tasks, selection)
      case _ =>
        IO.pure(validationFailure(NonEmptyChain.one("Indica le ore di lavoro oppure le lavorazioni da simulare, non entrambe.")).asLeft)

  /** Loads the selected catalog templates and their catalog tasks; duplicate ids are allowed and instantiate the template multiple times. */
  private def resolveManufacturings(
      manufacturings: ManufacturingApp.Store,
      tasks: TaskApp.Store,
      ids: NonEmptyList[UUID],
  ): IO[Either[ApiFailure, SimulationDemand]] =
    ManufacturingApp.getMany(manufacturings, ids.toList.map(ManufacturingId(_))).flatMap { found =>
      ids.traverse(id => found.get(ManufacturingId(id))) match
        case None =>
          val missing = ids.toList.filterNot(id => found.contains(ManufacturingId(id))).distinct
          IO.pure(
            (StatusCode.UnprocessableEntity ->
              ApiError("unknown-manufacturings", "Una o più lavorazioni a catalogo indicate non esistono.", missing.map(_.toString))).asLeft,
          )
        case Some(templates) =>
          TaskApp.getMany(tasks, templates.toList.flatMap(_.taskIds.toList)).map { catalog =>
            templates.traverse(template => template.taskIds.traverse(catalog.get).map(template -> _)) match
              case Some(selection) => SimulationDemand.FromManufacturings(selection).asRight
              case None =>
                val missingTasks = templates.toList.flatMap(_.taskIds.toList).filterNot(catalog.contains).distinct
                (StatusCode.UnprocessableEntity ->
                  ApiError(
                    "unknown-tasks",
                    "Una o più task a catalogo usate dalle lavorazioni scelte non esistono.",
                    missingTasks.map(_.toString),
                  )).asLeft
          }
    }

  private def currentPlanningAttempt(backend: PlanningApp.PlanningBackend): IO[Either[ApiFailure, PlanningStateDto]] =
    backend.current.map(aggregate => PlanningStateDto.fromAggregateState(aggregate).leftMap(error => StatusCode.InternalServerError -> error))

  private def validationFailure(errors: NonEmptyChain[String]): ApiFailure =
    StatusCode.UnprocessableEntity -> ApiError("invalid-planning-request", "La richiesta di pianificazione non è valida.", errors.toChain.toList)

  private def entityLoadFailure(error: PlanningEntityGateway.LoadError): ApiFailure =
    error match
      case PlanningEntityGateway.LoadError.UnknownOrders(ids) =>
        StatusCode.UnprocessableEntity -> ApiError("unknown-orders", "Uno o più ordini indicati non esistono o non sono aperti.", ids.map(_.toString))
      case PlanningEntityGateway.LoadError.UnknownEmployees(ids) =>
        StatusCode.UnprocessableEntity -> ApiError("unknown-employees", "Uno o più dipendenti indicati non esistono.", ids.map(_.toString))

  private def commandRejected(errors: NonEmptyChain[PlanningError]): ApiFailure =
    StatusCode.Conflict -> ApiError(
      "planning-command-rejected",
      "La pianificazione è stata rifiutata.",
      errors.toChain.toList.map(PlanningDomainErrorDto.fromDomain(_).message),
    )
end PlanningRoutes
