package io.github.nicolasfara.rstmanager.planning.service

import java.util.UUID

import io.github.nicolasfara.rstmanager.hr.domain.Employee
import io.github.nicolasfara.rstmanager.hr.domain.calendar.CompanyCalendar
import io.github.nicolasfara.rstmanager.planning.{ PlanningError, PlanningRequest, PlanningRequestId, PlanningTrigger }
import io.github.nicolasfara.rstmanager.planning.service.PlanningApiDtos.{ PlanningDomainErrorDto, given }
import io.github.nicolasfara.rstmanager.time.DateTimes.*
import io.github.nicolasfara.rstmanager.work.domain.order.Order

import cats.data.NonEmptyChain
import cats.effect.IO
import cats.effect.std.Mutex
import org.typelevel.log4cats.slf4j.Slf4jLogger

trait PlanningRecalculator:
  def recalculate(trigger: PlanningTrigger): IO[PlanningRecalculationResult]
  def recalculate(cause: PlanningRecalculationCause): IO[PlanningRecalculationResult]

  /**
   * Runs `attempt` while no recalculation runs, and holds the recalculations back until it is done: a planning attempt computed outside of the
   * recalculations (the manual one of the API) takes its turn like them, so no two attempts race on the planning stream. Not reentrant: `attempt`
   * must not recalculate.
   */
  def serialized[A](attempt: IO[A]): IO[A]

final case class PlanningRecalculationResult(commandId: Option[String], errors: List[String])

final case class PlanningRecalculationCause(trigger: PlanningTrigger, commandId: Option[String], requestId: Option[UUID])

object PlanningRecalculationCause:
  def manual(trigger: PlanningTrigger): PlanningRecalculationCause = PlanningRecalculationCause(trigger, None, None)

object PlanningRecalculationResult:
  val skipped: PlanningRecalculationResult = PlanningRecalculationResult(None, Nil)

object PlanningRecalculationService:
  private val logger = Slf4jLogger.getLogger[IO]

  type ComputePlan = (String, PlanningRequest, List[Order], List[Employee], CompanyCalendar) => IO[Either[NonEmptyChain[PlanningError], String]]

  /** The recalculator over the planning backend: each command is stamped with the time of its request, which `clock` gives. */
  def apply(backend: PlanningApp.PlanningBackend, gateway: PlanningEntityGateway, clock: PlanningClock): IO[PlanningRecalculator] =
    withClock(gateway, clock) { (commandId, request, orders, employees, calendar) =>
      PlanningApp.computePlanWithCommandId(backend, commandId, request.requestedOn, request, orders, employees, calendar)
    }

  def fromCompute(gateway: PlanningEntityGateway)(compute: ComputePlan): IO[PlanningRecalculator] =
    withClock(gateway, PlanningClock.business)(compute)

  /** A recalculator reading the time from `clock`: every request starts on the clock's business day. */
  def withClock(gateway: PlanningEntityGateway, clock: PlanningClock)(compute: ComputePlan): IO[PlanningRecalculator] =
    Mutex[IO].map(DefaultPlanningRecalculator(gateway, clock, compute, _))

  /**
   * Recalculations run one at a time (`turn`), each loading its snapshot only once the previous one is persisted.
   *
   * Two recalculations racing would both load a snapshot and send a `ComputePlan` carrying it; the one losing the race on the planning stream is
   * retried by edomata with the same command, hence with its own snapshot, and persisted last: the plan would then miss the change the winner had
   * seen. In turns, the last plan persisted is always computed from the latest snapshot.
   */
  private final class DefaultPlanningRecalculator(gateway: PlanningEntityGateway, clock: PlanningClock, compute: ComputePlan, turn: Mutex[IO])
      extends PlanningRecalculator:
    override def recalculate(trigger: PlanningTrigger): IO[PlanningRecalculationResult] =
      recalculate(PlanningRecalculationCause.manual(trigger))

    override def recalculate(cause: PlanningRecalculationCause): IO[PlanningRecalculationResult] =
      serialized(run(cause)).attempt.flatMap {
        case Right(result) => IO.pure(result)
        case Left(error) =>
          val message = s"Planning recalculation failed unexpectedly for ${cause.trigger}: $error"
          logger.error(error)(message).as(PlanningRecalculationResult(None, List(message)))
      }

    override def serialized[A](attempt: IO[A]): IO[A] = turn.lock.surround(attempt)

    private def run(cause: PlanningRecalculationCause): IO[PlanningRecalculationResult] =
      gateway.snapshot(None, None).flatMap {
        case Left(error) =>
          val messages = List(loadErrorMessage(error))
          logger.warn(messages.mkString("; ")).as(PlanningRecalculationResult(None, messages))
        case Right(snapshot) =>
          for
            commandId <- cause.commandId.fold(IO.randomUUID.map(_.toString))(IO.pure)
            request <- buildRequest(cause, snapshot)
            result <- compute(commandId, request, snapshot.orders, snapshot.employees, snapshot.calendar).flatMap {
              case Left(errors) =>
                val messages = errors.toChain.toList.map(PlanningDomainErrorDto.fromDomain(_).message)
                logger.warn(messages.mkString("; ")).as(PlanningRecalculationResult(None, messages))
              case Right(acceptedCommandId) =>
                IO.pure(PlanningRecalculationResult(Some(acceptedCommandId), Nil))
            }
          yield result
      }

    private def buildRequest(cause: PlanningRecalculationCause, snapshot: PlanningEntityGateway.Snapshot): IO[PlanningRequest] =
      for
        requestId <- cause.requestId.fold(IO.randomUUID)(IO.pure)
        requestedOn <- clock.now
      yield PlanningRequest(
        PlanningRequestId(requestId),
        requestedOn.startOfDay,
        cause.trigger,
        requestedOn,
        snapshot.orders.map(_.data.id),
      )

    private def loadErrorMessage(error: PlanningEntityGateway.LoadError): String =
      error match
        case PlanningEntityGateway.LoadError.UnknownOrders(ids) =>
          s"Planning recalculation could not load open orders: ${ids.mkString(", ")}"
        case PlanningEntityGateway.LoadError.UnknownEmployees(ids) =>
          s"Planning recalculation could not load employees: ${ids.mkString(", ")}"
  end DefaultPlanningRecalculator
end PlanningRecalculationService
