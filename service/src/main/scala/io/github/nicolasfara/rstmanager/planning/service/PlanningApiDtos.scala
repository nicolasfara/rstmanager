package io.github.nicolasfara.rstmanager.planning.service

import java.time.ZonedDateTime
import java.time.format.DateTimeFormatter
import java.util.UUID

import io.github.nicolasfara.rstmanager.api.PlanningDtos
import io.github.nicolasfara.rstmanager.planning.*
import io.github.nicolasfara.rstmanager.planning.events.PlanningEvent
import io.github.nicolasfara.rstmanager.service.http.ApiError
import io.github.nicolasfara.rstmanager.service.http.RequestParsing.{
  formatDateTime as formatDate,
  normalizeKind,
  parseDateTime as parseDate,
  required,
}
import io.github.nicolasfara.rstmanager.warehouse.domain.BusinessCalendar
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.ScheduledManufacturingId
import io.github.nicolasfara.rstmanager.work.domain.order.OrderId
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTaskId

import cats.data.ValidatedNec
import cats.syntax.all.*
import edomata.backend.eventsourcing.AggregateState
import io.circe.Codec as CirceCodec
import io.circe.generic.semiauto.deriveCodec
import sttp.tapir.Schema

/** JSON-facing DTOs and conversions for the planning REST API. */
object PlanningApiDtos:
  export io.github.nicolasfara.rstmanager.api.Dtos.HealthResponse
  export io.github.nicolasfara.rstmanager.api.PlanningDtos.{
    CandidateEmployeeDto,
    DailyScheduleDto,
    DelayedManufacturingDto,
    DelayedOrderDto,
    InProgressPlanningDto,
    InducedDelayDto,
    LateManufacturingDto,
    OrderFeasibilityResponse,
    OrderSimulationRequest,
    OrderSimulationResponse,
    PlanningAttemptRequest,
    PlanningAttemptResponse,
    PlanningDomainErrorDto,
    PlanningRequestDto,
    PlanningResultDto,
    PlanningStateDto,
    PlanningTriggerDto,
    PlanningWarningDto,
    ScheduledTaskSliceDto,
    UnplannedOrderDto,
    UnplannedReasonDto,
    UnplannedTaskDto,
  }

  given planningAttemptRequestOps: AnyRef with
    extension (dto: PlanningAttemptRequest)
      def toDomain(now: ZonedDateTime, generatedRequestId: UUID): ValidatedNec[String, PlanningAttemptInput] =
        import dto.*
        (
          id.getOrElse(generatedRequestId).validNec,
          parseDate(startOn, "startOn"),
          trigger.toDomain("trigger"),
          requestedOn.traverse(parseDate(_, "requestedOn")).map(_.getOrElse(now)),
        ).mapN { (requestId, startDate, trigger, requestedDate) =>
          PlanningAttemptInput(requestId, startDate, trigger, requestedDate, orderIds, employeeIds)
        }

  given planningAttemptRequestCompanionOps: AnyRef with
    extension (companion: PlanningDtos.PlanningAttemptRequest.type)
      def example: PlanningAttemptRequest =
        PlanningAttemptRequest(
          None,
          "2026-06-15T00:00:00.000Z",
          PlanningTriggerDto("daily_planning", None, None, None),
          Some("2026-06-14T09:30:00.000Z"),
          None,
          None,
        )

  /** A validated planning request draft together with optional entity selections the route must load before dispatching the command. */
  final case class PlanningAttemptInput(
      id: UUID,
      startOn: ZonedDateTime,
      trigger: PlanningTrigger,
      requestedOn: ZonedDateTime,
      orderIds: Option[List[UUID]],
      employeeIds: Option[List[UUID]],
  ):
    def toPlanningRequest(openOrderIds: List[OrderId]): PlanningRequest =
      PlanningRequest(PlanningRequestId(id), startOn, trigger, requestedOn, openOrderIds)

  given planningStateDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.PlanningStateDto.type)
      def fromAggregateState(aggregate: AggregateState[Planning, PlanningEvent, PlanningError]): Either[ApiError, PlanningStateDto] =
        aggregate match
          case AggregateState.Valid(state, version) => fromDomain(state, version).asRight
          case AggregateState.Conflicted(_, _, errors) =>
            ApiError(
              "planning-state-conflicted",
              "Lo stato della pianificazione non si può ricostruire dallo storico degli eventi.",
              errors.toChain.toList.map(PlanningDomainErrorDto.fromDomain(_).message),
            ).asLeft

      private def fromDomain(state: Planning, version: Long): PlanningStateDto =
        state match
          case Planning.NewPlanning =>
            PlanningStateDto("new", version, None, None, None, Nil, None, None)
          case Planning.InProgressPlanning(request, slices, delayedOrders, delayedManufacturings, unplannedOrders, warnings) =>
            PlanningStateDto(
              "in_progress",
              version,
              Some(PlanningRequestDto.fromDomain(request)),
              None,
              Some(
                InProgressPlanningDto(
                  slices.toList.map(ScheduledTaskSliceDto.fromDomain),
                  delayedOrders.toList.map(DelayedOrderDto.fromDomain),
                  delayedManufacturings.toList.map(DelayedManufacturingDto.fromDomain),
                  unplannedOrders.toList.map(UnplannedOrderDto.fromDomain),
                  warnings.toList.map(PlanningWarningDto.fromDomain),
                ),
              ),
              Nil,
              None,
              None,
            )
          case Planning.CompletedPlanning(request, result, completedOn) =>
            PlanningStateDto(
              "completed",
              version,
              Some(PlanningRequestDto.fromDomain(request)),
              Some(PlanningResultDto.fromDomain(result)),
              None,
              Nil,
              Some(formatDate(completedOn)),
              None,
            )
          case Planning.RejectedPlanning(request, errors, rejectedOn) =>
            PlanningStateDto(
              "rejected",
              version,
              Some(PlanningRequestDto.fromDomain(request)),
              None,
              None,
              errors.toList.map(PlanningDomainErrorDto.fromDomain),
              None,
              Some(formatDate(rejectedOn)),
            )
    end extension
  end planningStateDtoCompanionOps

  given planningRequestDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.PlanningRequestDto.type)
      def fromDomain(request: PlanningRequest): PlanningRequestDto =
        PlanningRequestDto(
          request.id.value,
          formatDate(request.startOn),
          PlanningTriggerDto.fromDomain(request.trigger),
          formatDate(request.requestedOn),
          request.openOrderIds.map(_.value),
        )

  given planningTriggerDtoOps: AnyRef with
    extension (dto: PlanningTriggerDto)
      def toDomain(path: String): ValidatedNec[String, PlanningTrigger] =
        import dto.*
        normalizeKind(kind) match
          case "daily_planning" | "dailyplanning" => PlanningTrigger.DailyPlanning.validNec
          case "order_changed" | "orderchanged" =>
            required(orderId, s"$path.orderId").map(id => PlanningTrigger.OrderChanged(OrderId(id)))
          case "manufacturing_changed" | "manufacturingchanged" =>
            (
              required(orderId, s"$path.orderId").map(OrderId(_)),
              required(manufacturingId, s"$path.manufacturingId").map(ScheduledManufacturingId(_)),
            ).mapN(PlanningTrigger.ManufacturingChanged.apply)
          case "task_changed" | "taskchanged" =>
            (
              required(orderId, s"$path.orderId").map(OrderId(_)),
              required(manufacturingId, s"$path.manufacturingId").map(ScheduledManufacturingId(_)),
              required(taskId, s"$path.taskId").map(ScheduledTaskId(_)),
            ).mapN(PlanningTrigger.TaskChanged.apply)
          case "workforce_capacity_changed" | "workforcecapacitychanged" => PlanningTrigger.WorkforceCapacityChanged.validNec
          case "manual_recovery" | "manualrecovery" => PlanningTrigger.ManualRecovery.validNec
          case other =>
            s"$path.kind '$other' non è un valore ammesso: usa daily_planning, order_changed, manufacturing_changed, task_changed, workforce_capacity_changed oppure manual_recovery.".invalidNec
    end extension
  end planningTriggerDtoOps

  given planningTriggerDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.PlanningTriggerDto.type)
      def fromDomain(trigger: PlanningTrigger): PlanningTriggerDto =
        trigger match
          case PlanningTrigger.DailyPlanning => PlanningTriggerDto("daily_planning", None, None, None)
          case PlanningTrigger.OrderChanged(orderId) => PlanningTriggerDto("order_changed", Some(orderId.value), None, None)
          case PlanningTrigger.ManufacturingChanged(orderId, manufacturingId) =>
            PlanningTriggerDto("manufacturing_changed", Some(orderId.value), Some(manufacturingId.value), None)
          case PlanningTrigger.TaskChanged(orderId, manufacturingId, taskId) =>
            PlanningTriggerDto("task_changed", Some(orderId.value), Some(manufacturingId.value), Some(taskId.value))
          case PlanningTrigger.WorkforceCapacityChanged => PlanningTriggerDto("workforce_capacity_changed", None, None, None)
          case PlanningTrigger.ManualRecovery => PlanningTriggerDto("manual_recovery", None, None, None)

  given planningResultDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.PlanningResultDto.type)
      def fromDomain(result: PlanningResult): PlanningResultDto =
        PlanningResultDto(
          result.schedules.map(DailyScheduleDto.fromDomain),
          result.delayedOrders.map(DelayedOrderDto.fromDomain),
          result.delayedManufacturings.map(DelayedManufacturingDto.fromDomain),
          result.unplannedOrders.map(UnplannedOrderDto.fromDomain),
          result.warnings.map(PlanningWarningDto.fromDomain),
        )

  given dailyScheduleDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.DailyScheduleDto.type)
      def fromDomain(schedule: DailySchedule): DailyScheduleDto =
        DailyScheduleDto(formatDate(schedule.day), schedule.slices.toList.map(ScheduledTaskSliceDto.fromDomain))

  given scheduledTaskSliceDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.ScheduledTaskSliceDto.type)
      def fromDomain(slice: ScheduledTaskSlice): ScheduledTaskSliceDto =
        ScheduledTaskSliceDto(
          slice.orderId.value,
          slice.manufacturingId.value,
          slice.taskId.value,
          formatDate(slice.day),
          CandidateEmployeeDto.fromDomain(slice.candidateEmployee),
          slice.remainingDurationAfterSlice.value,
        )

  given candidateEmployeeDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.CandidateEmployeeDto.type)
      def fromDomain(candidate: CandidateEmployee): CandidateEmployeeDto =
        CandidateEmployeeDto(candidate.employeeId.value, candidate.availableHours.value, candidate.assignedDuration.value)

  given delayedOrderDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.DelayedOrderDto.type)
      def fromDomain(delay: DelayedOrder): DelayedOrderDto =
        DelayedOrderDto(delay.orderId.value, formatDate(delay.deadline), formatDate(delay.plannedCompletion))

  given delayedManufacturingDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.DelayedManufacturingDto.type)
      def fromDomain(delay: DelayedManufacturing): DelayedManufacturingDto =
        DelayedManufacturingDto(
          delay.orderId.value,
          delay.manufacturingId.value,
          formatDate(delay.expectedCompletionDate),
          formatDate(delay.computedCompletionDate),
        )

  given unplannedOrderDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.UnplannedOrderDto.type)
      def fromDomain(unplannedOrder: UnplannedOrder): UnplannedOrderDto =
        UnplannedOrderDto(unplannedOrder.orderId.value, unplannedOrder.blockedTasks.toList.map(UnplannedTaskDto.fromDomain))

  given unplannedTaskDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.UnplannedTaskDto.type)
      def fromDomain(unplannedTask: UnplannedTask): UnplannedTaskDto =
        UnplannedTaskDto(unplannedTask.manufacturingId.value, unplannedTask.taskId.value, UnplannedReasonDto.fromDomain(unplannedTask.reason))

  given unplannedReasonDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.UnplannedReasonDto.type)
      def fromDomain(reason: UnplannedReason): UnplannedReasonDto =
        reason match
          case UnplannedReason.NoFutureCapacity(requiredDuration) =>
            UnplannedReasonDto(
              "no_future_capacity",
              s"Nessun giorno di produzione futuro ha ${formatDuration(requiredDuration.value)} di lavoro disponibili.",
              Some(requiredDuration.value),
              Nil,
              None,
            )
          case UnplannedReason.DependencyCycle(cycle) =>
            UnplannedReasonDto(
              "dependency_cycle",
              "Le dipendenze fra le task della lavorazione formano un ciclo.",
              None,
              cycle.toList.map(_.value).sortBy(_.toString),
              None,
            )
          case UnplannedReason.MissingManufacturingDependency(dependency) =>
            UnplannedReasonDto(
              "missing_manufacturing_dependency",
              s"La lavorazione $dependency da cui dipende non fa parte dell'ordine.",
              None,
              Nil,
              Some(dependency.value),
            )
          case UnplannedReason.ManufacturingDependencyCycle(cycle) =>
            UnplannedReasonDto(
              "manufacturing_dependency_cycle",
              "Le dipendenze fra le lavorazioni dell'ordine formano un ciclo.",
              None,
              cycle.toList.map(_.value).sortBy(_.toString),
              None,
            )
          case UnplannedReason.MissingDependency(dependency) =>
            UnplannedReasonDto(
              "missing_dependency",
              s"La task $dependency da cui dipende non fa parte della lavorazione.",
              None,
              Nil,
              Some(dependency.value),
            )
          case UnplannedReason.BlockedByDependency(dependency) =>
            UnplannedReasonDto(
              "blocked_by_dependency",
              s"La task è bloccata dalla task $dependency, che non è pianificata.",
              None,
              Nil,
              Some(dependency.value),
            )
    end extension
  end unplannedReasonDtoCompanionOps

  given planningWarningDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.PlanningWarningDto.type)
      def fromDomain(warning: PlanningWarning): PlanningWarningDto = PlanningWarningDto(warning.message)

  given orderSimulationRequestCompanionOps: AnyRef with
    extension (companion: PlanningDtos.OrderSimulationRequest.type) def example: OrderSimulationRequest = OrderSimulationRequest(Some(2400), None)

  given orderSimulationResponseCompanionOps: AnyRef with
    extension (companion: PlanningDtos.OrderSimulationResponse.type)
      def fromDomain(result: OrderSimulationService.SimulationResult): OrderSimulationResponse =
        OrderSimulationResponse(
          result.estimatedCompletionDate.isDefined,
          result.totalMinutes,
          result.startDate.map(formatDate),
          result.estimatedCompletionDate.map(formatDate),
          result.unplannedReasons.map(UnplannedReasonDto.fromDomain),
        )

  given orderFeasibilityResponseCompanionOps: AnyRef with
    extension (companion: PlanningDtos.OrderFeasibilityResponse.type)
      def fromDomain(deadline: ZonedDateTime, result: OrderFeasibilityService.FeasibilityResult): OrderFeasibilityResponse =
        OrderFeasibilityResponse(
          result.plannedCompletion.map(formatDate),
          formatDate(deadline),
          result.late,
          result.hasDelay,
          result.lateManufacturings.map(late => LateManufacturingDto(late.code, formatDate(late.completionDate), formatDate(late.plannedCompletion))),
          result.inducedDelays.map(delay =>
            InducedDelayDto(delay.orderId.value, delay.number, formatDate(delay.deadline), delay.plannedCompletion.map(formatDate)),
          ),
          result.suggestedDeadline.map(formatDate),
          result.unplannedReasons.map(UnplannedReasonDto.fromDomain),
        )

  given planningDomainErrorDtoCompanionOps: AnyRef with
    extension (companion: PlanningDtos.PlanningDomainErrorDto.type)
      def fromDomain(error: PlanningError): PlanningDomainErrorDto =
        error match
          case PlanningError.InvalidEmployeeAssignment(availableHours, assignedDuration) =>
            PlanningDomainErrorDto(
              "invalid_employee_assignment",
              s"Il lavoro assegnato (${formatDuration(assignedDuration.value)}) supera le ${availableHours.value} ore disponibili.",
            )
          case PlanningError.InvalidOrderDelay(orderId, expectedDeliveryDate, promisedDeliveryDate) =>
            PlanningDomainErrorDto(
              "invalid_order_delay",
              s"Ordine $orderId: il completamento pianificato ${displayDate(promisedDeliveryDate)} non è successivo alla scadenza del lavoro ${displayDate(expectedDeliveryDate)}.",
            )
          case PlanningError.InvalidManufacturingDelay(orderId, manufacturingId, expectedCompletionDate, computedCompletionDate) =>
            PlanningDomainErrorDto(
              "invalid_manufacturing_delay",
              s"Lavorazione $manufacturingId dell'ordine $orderId: la data calcolata ${displayDate(computedCompletionDate)} non è successiva alla data prevista ${displayDate(expectedCompletionDate)}.",
            )
          case PlanningError.EmptyDailySchedule(day) =>
            PlanningDomainErrorDto("empty_daily_schedule", s"Il piano del giorno ${displayDate(day)} non contiene lavoro.")
          case PlanningError.TaskSliceOutsideScheduleDay(scheduleDay, sliceDay) =>
            PlanningDomainErrorDto(
              "task_slice_outside_schedule_day",
              s"Una parte di task del ${displayDate(sliceDay)} è fuori dal giorno pianificato ${displayDate(scheduleDay)}.",
            )
          case PlanningError.ManufacturingDeadlineExceeded(orderId, manufacturingId, expectedDate, computedDate) =>
            PlanningDomainErrorDto(
              "manufacturing_deadline_exceeded",
              s"Lavorazione $manufacturingId dell'ordine $orderId: termina il ${displayDate(computedDate)}, dopo la data prevista ${displayDate(expectedDate)}.",
            )
          case PlanningError.TaskCannotBeScheduled(orderId, manufacturingId, taskId, day, blockingConstraint) =>
            PlanningDomainErrorDto(
              "task_cannot_be_scheduled",
              s"La task $taskId della lavorazione $manufacturingId (ordine $orderId) non si può pianificare il ${displayDate(day)}: $blockingConstraint.",
            )
          case PlanningError.PlanningAlreadyInProgress(requestId) =>
            PlanningDomainErrorDto("planning_already_in_progress", s"La pianificazione $requestId è già in corso.")
          case PlanningError.PlanningMustBeInProgress =>
            PlanningDomainErrorDto("planning_must_be_in_progress", "Questa operazione richiede una pianificazione in corso.")
          case PlanningError.PlanningMustBeConcluded =>
            PlanningDomainErrorDto("planning_must_be_concluded", "La pianificazione non si è conclusa.")
    end extension
  end planningDomainErrorDtoCompanionOps

  /** A duration given in total minutes, as the messages write it: `1 h 35 min`, `2 h`, `45 min`. */
  private def formatDuration(minutes: Int): String =
    (minutes / 60, minutes % 60) match
      case (0, mm) => s"$mm min"
      case (hh, 0) => s"$hh h"
      case (hh, mm) => s"$hh h $mm min"

  /** A date-time as the messages write it: the business day (`Europe/Rome`) as `DD/MM/YYYY`, never the wire format. */
  private def displayDate(dateTime: ZonedDateTime): String = BusinessCalendar.day(dateTime).format(displayDateFormat).nn

  private val displayDateFormat = DateTimeFormatter.ofPattern("dd/MM/yyyy").nn

  given CirceCodec[HealthResponse] = deriveCodec
  given CirceCodec[PlanningAttemptRequest] = deriveCodec
  given CirceCodec[PlanningAttemptResponse] = deriveCodec
  given CirceCodec[PlanningStateDto] = deriveCodec
  given CirceCodec[PlanningRequestDto] = deriveCodec
  given CirceCodec[PlanningTriggerDto] = deriveCodec
  given CirceCodec[InProgressPlanningDto] = deriveCodec
  given CirceCodec[PlanningResultDto] = deriveCodec
  given CirceCodec[DailyScheduleDto] = deriveCodec
  given CirceCodec[ScheduledTaskSliceDto] = deriveCodec
  given CirceCodec[CandidateEmployeeDto] = deriveCodec
  given CirceCodec[DelayedOrderDto] = deriveCodec
  given CirceCodec[DelayedManufacturingDto] = deriveCodec
  given CirceCodec[UnplannedOrderDto] = deriveCodec
  given CirceCodec[UnplannedTaskDto] = deriveCodec
  given CirceCodec[UnplannedReasonDto] = deriveCodec
  given CirceCodec[PlanningWarningDto] = deriveCodec
  given CirceCodec[PlanningDomainErrorDto] = deriveCodec
  given CirceCodec[OrderSimulationRequest] = deriveCodec
  given CirceCodec[OrderSimulationResponse] = deriveCodec
  given CirceCodec[InducedDelayDto] = deriveCodec
  given CirceCodec[LateManufacturingDto] = deriveCodec
  given CirceCodec[OrderFeasibilityResponse] = deriveCodec

  given Schema[HealthResponse] = Schema.derived
  given Schema[PlanningTriggerDto] = Schema.derived
  given Schema[PlanningRequestDto] = Schema.derived
  given Schema[CandidateEmployeeDto] = Schema.derived
  given Schema[ScheduledTaskSliceDto] = Schema.derived
  given Schema[DelayedOrderDto] = Schema.derived
  given Schema[DelayedManufacturingDto] = Schema.derived
  given Schema[UnplannedReasonDto] = Schema.derived
  given Schema[UnplannedTaskDto] = Schema.derived
  given Schema[UnplannedOrderDto] = Schema.derived
  given Schema[PlanningWarningDto] = Schema.derived
  given Schema[OrderSimulationRequest] = Schema.derived
  given Schema[OrderSimulationResponse] = Schema.derived
  given Schema[InducedDelayDto] = Schema.derived
  given Schema[LateManufacturingDto] = Schema.derived
  given Schema[OrderFeasibilityResponse] = Schema.derived
  given Schema[PlanningResultDto] = Schema.derived
  given Schema[DailyScheduleDto] = Schema.derived
  given Schema[PlanningDomainErrorDto] = Schema.derived
  given Schema[InProgressPlanningDto] = Schema.derived
  given Schema[PlanningStateDto] = Schema.derived
  given Schema[PlanningAttemptRequest] = Schema.derived
  given Schema[PlanningAttemptResponse] = Schema.derived
end PlanningApiDtos
