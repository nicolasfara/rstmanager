package io.github.nicolasfara.rstmanager.planning.service

import java.util.{ Locale, UUID }

import io.github.nicolasfara.rstmanager.planning.*
import io.github.nicolasfara.rstmanager.planning.events.PlanningEvent
import io.github.nicolasfara.rstmanager.service.http.ApiError
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.ScheduledManufacturingId
import io.github.nicolasfara.rstmanager.work.domain.order.OrderId
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTaskId

import cats.data.ValidatedNec
import cats.syntax.all.*
import com.github.nscala_time.time.Imports.DateTime
import edomata.backend.eventsourcing.AggregateState
import io.circe.Codec as CirceCodec
import io.circe.generic.semiauto.deriveCodec
import sttp.tapir.Schema

/** JSON-facing DTOs and conversions for the planning REST API. */
object PlanningApiDtos:
  final case class HealthResponse(status: String, service: String, docsUrl: String)

  final case class PlanningAttemptRequest(
      id: Option[UUID],
      startOn: String,
      trigger: PlanningTriggerDto,
      requestedOn: Option[String],
      orderIds: Option[List[UUID]],
      employeeIds: Option[List[UUID]],
  ):
    def toDomain(now: DateTime, generatedRequestId: UUID): ValidatedNec[String, PlanningAttemptInput] =
      (
        id.getOrElse(generatedRequestId).validNec,
        parseDate(startOn, "startOn"),
        trigger.toDomain("trigger"),
        requestedOn.traverse(parseDate(_, "requestedOn")).map(_.getOrElse(now)),
      ).mapN { (requestId, startDate, trigger, requestedDate) =>
        PlanningAttemptInput(requestId, startDate, trigger, requestedDate, orderIds, employeeIds)
      }

  object PlanningAttemptRequest:
    val example: PlanningAttemptRequest =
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
      startOn: DateTime,
      trigger: PlanningTrigger,
      requestedOn: DateTime,
      orderIds: Option[List[UUID]],
      employeeIds: Option[List[UUID]],
  ):
    def toPlanningRequest(openOrderIds: List[OrderId]): PlanningRequest =
      PlanningRequest(PlanningRequestId(id), startOn, trigger, requestedOn, openOrderIds)

  final case class PlanningAttemptResponse(commandId: String, planning: PlanningStateDto)

  final case class PlanningStateDto(
      status: String,
      version: Long,
      request: Option[PlanningRequestDto],
      result: Option[PlanningResultDto],
      inProgress: Option[InProgressPlanningDto],
      errors: List[PlanningDomainErrorDto],
      completedOn: Option[String],
      rejectedOn: Option[String],
  )

  object PlanningStateDto:
    def fromAggregateState(aggregate: AggregateState[Planning, PlanningEvent, PlanningError]): Either[ApiError, PlanningStateDto] =
      aggregate match
        case AggregateState.Valid(state, version) => fromDomain(state, version).asRight
        case AggregateState.Conflicted(_, _, errors) =>
          ApiError(
            "planning-state-conflicted",
            "Planning state cannot be replayed cleanly from the event journal.",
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
  end PlanningStateDto

  final case class PlanningRequestDto(id: UUID, startOn: String, trigger: PlanningTriggerDto, requestedOn: String, openOrderIds: List[UUID])

  object PlanningRequestDto:
    def fromDomain(request: PlanningRequest): PlanningRequestDto =
      PlanningRequestDto(
        request.id.value,
        formatDate(request.startOn),
        PlanningTriggerDto.fromDomain(request.trigger),
        formatDate(request.requestedOn),
        request.openOrderIds.map(_.value),
      )

  final case class PlanningTriggerDto(kind: String, orderId: Option[UUID], manufacturingId: Option[UUID], taskId: Option[UUID]):
    def toDomain(path: String): ValidatedNec[String, PlanningTrigger] =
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
          s"$path.kind '$other' is not supported. Use daily_planning, order_changed, manufacturing_changed, task_changed, workforce_capacity_changed, or manual_recovery.".invalidNec
  end PlanningTriggerDto

  object PlanningTriggerDto:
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

  final case class InProgressPlanningDto(
      slices: List[ScheduledTaskSliceDto],
      delayedOrders: List[DelayedOrderDto],
      delayedManufacturings: List[DelayedManufacturingDto],
      unplannedOrders: List[UnplannedOrderDto],
      warnings: List[PlanningWarningDto],
  )

  final case class PlanningResultDto(
      schedules: List[DailyScheduleDto],
      delayedOrders: List[DelayedOrderDto],
      delayedManufacturings: List[DelayedManufacturingDto],
      unplannedOrders: List[UnplannedOrderDto],
      warnings: List[PlanningWarningDto],
  )

  object PlanningResultDto:
    def fromDomain(result: PlanningResult): PlanningResultDto =
      PlanningResultDto(
        result.schedules.map(DailyScheduleDto.fromDomain),
        result.delayedOrders.map(DelayedOrderDto.fromDomain),
        result.delayedManufacturings.map(DelayedManufacturingDto.fromDomain),
        result.unplannedOrders.map(UnplannedOrderDto.fromDomain),
        result.warnings.map(PlanningWarningDto.fromDomain),
      )

  final case class DailyScheduleDto(day: String, slices: List[ScheduledTaskSliceDto])

  object DailyScheduleDto:
    def fromDomain(schedule: DailySchedule): DailyScheduleDto =
      DailyScheduleDto(formatDate(schedule.day), schedule.slices.toList.map(ScheduledTaskSliceDto.fromDomain))

  final case class ScheduledTaskSliceDto(
      orderId: UUID,
      manufacturingId: UUID,
      taskId: UUID,
      day: String,
      candidateEmployee: CandidateEmployeeDto,
      remainingMinutesAfterSlice: Int,
  )

  object ScheduledTaskSliceDto:
    def fromDomain(slice: ScheduledTaskSlice): ScheduledTaskSliceDto =
      ScheduledTaskSliceDto(
        slice.orderId.value,
        slice.manufacturingId.value,
        slice.taskId.value,
        formatDate(slice.day),
        CandidateEmployeeDto.fromDomain(slice.candidateEmployee),
        slice.remainingDurationAfterSlice.value,
      )

  final case class CandidateEmployeeDto(employeeId: UUID, availableHours: Int, assignedMinutes: Int)

  object CandidateEmployeeDto:
    def fromDomain(candidate: CandidateEmployee): CandidateEmployeeDto =
      CandidateEmployeeDto(candidate.employeeId.value, candidate.availableHours.value, candidate.assignedDuration.value)

  final case class DelayedOrderDto(orderId: UUID, expectedDeliveryDate: String, promisedDeliveryDate: String)

  object DelayedOrderDto:
    def fromDomain(delay: DelayedOrder): DelayedOrderDto =
      DelayedOrderDto(delay.orderId.value, formatDate(delay.deadline), formatDate(delay.plannedCompletion))

  final case class DelayedManufacturingDto(
      orderId: UUID,
      manufacturingId: UUID,
      expectedCompletionDate: String,
      computedCompletionDate: String,
  )

  object DelayedManufacturingDto:
    def fromDomain(delay: DelayedManufacturing): DelayedManufacturingDto =
      DelayedManufacturingDto(
        delay.orderId.value,
        delay.manufacturingId.value,
        formatDate(delay.expectedCompletionDate),
        formatDate(delay.computedCompletionDate),
      )

  final case class UnplannedOrderDto(orderId: UUID, blockedTasks: List[UnplannedTaskDto])

  object UnplannedOrderDto:
    def fromDomain(unplannedOrder: UnplannedOrder): UnplannedOrderDto =
      UnplannedOrderDto(unplannedOrder.orderId.value, unplannedOrder.blockedTasks.toList.map(UnplannedTaskDto.fromDomain))

  final case class UnplannedTaskDto(manufacturingId: UUID, taskId: UUID, reason: UnplannedReasonDto)

  object UnplannedTaskDto:
    def fromDomain(unplannedTask: UnplannedTask): UnplannedTaskDto =
      UnplannedTaskDto(unplannedTask.manufacturingId.value, unplannedTask.taskId.value, UnplannedReasonDto.fromDomain(unplannedTask.reason))

  final case class UnplannedReasonDto(
      code: String,
      message: String,
      requiredMinutes: Option[Int],
      cycle: List[UUID],
      dependency: Option[UUID],
  )

  object UnplannedReasonDto:
    def fromDomain(reason: UnplannedReason): UnplannedReasonDto =
      reason match
        case UnplannedReason.NoFutureCapacity(requiredDuration) =>
          UnplannedReasonDto(
            "no_future_capacity",
            s"No future production day can provide ${formatDuration(requiredDuration.value)} of work.",
            Some(requiredDuration.value),
            Nil,
            None,
          )
        case UnplannedReason.DependencyCycle(cycle) =>
          UnplannedReasonDto(
            "dependency_cycle",
            "The manufacturing dependency graph contains a cycle.",
            None,
            cycle.toList.map(_.value).sortBy(_.toString),
            None,
          )
        case UnplannedReason.MissingManufacturingDependency(dependency) =>
          UnplannedReasonDto(
            "missing_manufacturing_dependency",
            s"Manufacturing dependency $dependency is not part of the order.",
            None,
            Nil,
            Some(dependency.value),
          )
        case UnplannedReason.ManufacturingDependencyCycle(cycle) =>
          UnplannedReasonDto(
            "manufacturing_dependency_cycle",
            "The order's manufacturing dependency graph contains a cycle.",
            None,
            cycle.toList.map(_.value).sortBy(_.toString),
            None,
          )
        case UnplannedReason.MissingDependency(dependency) =>
          UnplannedReasonDto(
            "missing_dependency",
            s"Task dependency $dependency is not present in the manufacturing.",
            None,
            Nil,
            Some(dependency.value),
          )
        case UnplannedReason.BlockedByDependency(dependency) =>
          UnplannedReasonDto("blocked_by_dependency", s"The task is blocked by unplanned dependency $dependency.", None, Nil, Some(dependency.value))
  end UnplannedReasonDto

  final case class PlanningWarningDto(message: String)

  object PlanningWarningDto:
    def fromDomain(warning: PlanningWarning): PlanningWarningDto = PlanningWarningDto(warning.message)

  /**
   * Order-simulation request: exactly one of `totalMinutes` (estimated total effort of the hypothetical order, in minutes) or `manufacturingIds`
   * (catalog manufacturing templates the order would need) must be provided.
   */
  final case class OrderSimulationRequest(totalMinutes: Option[Int], manufacturingIds: Option[List[UUID]])

  object OrderSimulationRequest:
    val example: OrderSimulationRequest = OrderSimulationRequest(Some(2400), None)

  final case class OrderSimulationResponse(
      feasible: Boolean,
      totalMinutes: Int,
      startDate: Option[String],
      estimatedCompletionDate: Option[String],
      reasons: List[UnplannedReasonDto],
  )

  object OrderSimulationResponse:
    def fromDomain(result: OrderSimulationService.SimulationResult): OrderSimulationResponse =
      OrderSimulationResponse(
        result.estimatedCompletionDate.isDefined,
        result.totalMinutes,
        result.startDate.map(formatDate),
        result.estimatedCompletionDate.map(formatDate),
        result.unplannedReasons.map(UnplannedReasonDto.fromDomain),
      )

  /** An existing order that would become late (or unplannable, `plannedCompletion` absent) only because the checked order is inserted. */
  final case class InducedDelayDto(orderId: UUID, number: String, deadline: String, plannedCompletion: Option[String])

  /** A manufacturing of the checked order that would finish after its own completion date. */
  final case class LateManufacturingDto(code: String, completionDate: String, plannedCompletion: String)

  /**
   * Whether an order about to be created fits the current plan with its work deadline (`promisedDeliveryDate`).
   *
   * `plannedCompletion` is absent when the order cannot be planned (see `reasons`); `suggestedDeadline` is the earliest work deadline without
   * avoidable delays, present only when there is one.
   */
  final case class OrderFeasibilityResponse(
      plannedCompletion: Option[String],
      deadline: String,
      late: Boolean,
      hasDelay: Boolean,
      lateManufacturings: List[LateManufacturingDto],
      inducedDelays: List[InducedDelayDto],
      suggestedDeadline: Option[String],
      reasons: List[UnplannedReasonDto],
  )

  object OrderFeasibilityResponse:
    def fromDomain(deadline: DateTime, result: OrderFeasibilityService.FeasibilityResult): OrderFeasibilityResponse =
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

  final case class PlanningDomainErrorDto(code: String, message: String)

  object PlanningDomainErrorDto:
    def fromDomain(error: PlanningError): PlanningDomainErrorDto =
      error match
        case PlanningError.InvalidEmployeeAssignment(availableHours, assignedDuration) =>
          PlanningDomainErrorDto(
            "invalid_employee_assignment",
            s"Assigned work ${formatDuration(assignedDuration.value)} exceeds available ${availableHours.value} hours.",
          )
        case PlanningError.InvalidOrderDelay(orderId, expectedDeliveryDate, promisedDeliveryDate) =>
          PlanningDomainErrorDto(
            "invalid_order_delay",
            s"Order $orderId planned completion ${formatDate(promisedDeliveryDate)} is not after work deadline ${formatDate(expectedDeliveryDate)}.",
          )
        case PlanningError.InvalidManufacturingDelay(orderId, manufacturingId, expectedCompletionDate, computedCompletionDate) =>
          PlanningDomainErrorDto(
            "invalid_manufacturing_delay",
            s"Manufacturing $manufacturingId for order $orderId computed date ${formatDate(computedCompletionDate)} is not after expected date ${formatDate(expectedCompletionDate)}.",
          )
        case PlanningError.EmptyDailySchedule(day) =>
          PlanningDomainErrorDto("empty_daily_schedule", s"Daily schedule for ${formatDate(day)} has no task slices.")
        case PlanningError.TaskSliceOutsideScheduleDay(scheduleDay, sliceDay) =>
          PlanningDomainErrorDto(
            "task_slice_outside_schedule_day",
            s"Task slice day ${formatDate(sliceDay)} is outside schedule day ${formatDate(scheduleDay)}.",
          )
        case PlanningError.ManufacturingDeadlineExceeded(orderId, manufacturingId, expectedDate, computedDate) =>
          PlanningDomainErrorDto(
            "manufacturing_deadline_exceeded",
            s"Manufacturing $manufacturingId for order $orderId completes on ${formatDate(computedDate)} after expected date ${formatDate(expectedDate)}.",
          )
        case PlanningError.TaskCannotBeScheduled(orderId, manufacturingId, taskId, day, blockingConstraint) =>
          PlanningDomainErrorDto(
            "task_cannot_be_scheduled",
            s"Task $taskId for manufacturing $manufacturingId and order $orderId cannot be scheduled on ${formatDate(day)}: $blockingConstraint.",
          )
        case PlanningError.PlanningAlreadyInProgress(requestId) =>
          PlanningDomainErrorDto("planning_already_in_progress", s"Planning request $requestId is already in progress.")
        case PlanningError.PlanningMustBeInProgress =>
          PlanningDomainErrorDto("planning_must_be_in_progress", "Planning must be in progress for this operation.")
        case PlanningError.PlanningMustBeConcluded =>
          PlanningDomainErrorDto("planning_must_be_concluded", "The planning attempt was not concluded.")
  end PlanningDomainErrorDto

  private def parseDate(value: String, path: String): ValidatedNec[String, DateTime] =
    Either
      .catchNonFatal(DateTime.parse(value))
      .leftMap(_ => s"$path must be an ISO-8601 date-time.")
      .toValidatedNec

  private def required[A](value: Option[A], path: String): ValidatedNec[String, A] =
    value.toValidNec(s"$path is required.")

  private def normalizeKind(value: String): String =
    value.trim.nn.toLowerCase(Locale.ROOT).nn.replace('-', '_').nn

  private def formatDate(value: DateTime): String = value.toString

  /** Formats a duration given in total minutes as `H:MM` (e.g. 95 -> "1:35"). */
  private def formatDuration(minutes: Int): String =
    val mm = minutes % 60
    s"${minutes / 60}:${if mm < 10 then s"0$mm" else mm.toString}"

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
