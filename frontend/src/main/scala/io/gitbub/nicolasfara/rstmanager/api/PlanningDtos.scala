package io.gitbub.nicolasfara.rstmanager.api

import java.util.UUID

import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

/** The API DTO mirrors of the planning board, its attempts, and the order simulation and feasibility checks, re-exported by [[Dtos]]. */
object PlanningDtos:
  // ---- Planning ----------------------------------------------------------------------------------

  final case class PlanningTriggerDto(kind: String, orderId: Option[UUID], manufacturingId: Option[UUID], taskId: Option[UUID])

  final case class PlanningAttemptRequest(
      id: Option[UUID],
      startOn: String,
      trigger: PlanningTriggerDto,
      requestedOn: Option[String],
      orderIds: Option[List[UUID]],
      employeeIds: Option[List[UUID]],
  )

  final case class CandidateEmployeeDto(employeeId: UUID, availableHours: Int, assignedMinutes: Int)

  final case class ScheduledTaskSliceDto(
      orderId: UUID,
      manufacturingId: UUID,
      taskId: UUID,
      day: String,
      candidateEmployee: CandidateEmployeeDto,
      remainingMinutesAfterSlice: Int,
  )

  final case class DailyScheduleDto(day: String, slices: List[ScheduledTaskSliceDto])

  final case class DelayedOrderDto(orderId: UUID, expectedDeliveryDate: String, promisedDeliveryDate: String)

  final case class DelayedManufacturingDto(
      orderId: UUID,
      manufacturingId: UUID,
      expectedCompletionDate: String,
      computedCompletionDate: String,
  )

  final case class UnplannedReasonDto(
      code: String,
      message: String,
      requiredMinutes: Option[Int],
      cycle: List[UUID],
      dependency: Option[UUID],
  )

  final case class UnplannedTaskDto(manufacturingId: UUID, taskId: UUID, reason: UnplannedReasonDto)
  final case class UnplannedOrderDto(orderId: UUID, blockedTasks: List[UnplannedTaskDto])
  final case class PlanningWarningDto(message: String)
  final case class PlanningDomainErrorDto(code: String, message: String)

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

  final case class PlanningRequestDto(
      id: UUID,
      startOn: String,
      trigger: PlanningTriggerDto,
      requestedOn: String,
      openOrderIds: List[UUID],
  )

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

  final case class PlanningAttemptResponse(commandId: String, planning: PlanningStateDto)

  /** Order-simulation request: exactly one of `totalMinutes` or `manufacturingIds` must be provided. */
  final case class OrderSimulationRequest(totalMinutes: Option[Int], manufacturingIds: Option[List[UUID]])

  final case class OrderSimulationResponse(
      feasible: Boolean,
      totalMinutes: Int,
      startDate: Option[String],
      estimatedCompletionDate: Option[String],
      reasons: List[UnplannedReasonDto],
  )

  /** An existing order that would become late (or unplannable, `plannedCompletion` absent) only because the checked order is inserted. */
  final case class InducedDelayDto(orderId: UUID, number: String, deadline: String, plannedCompletion: Option[String])

  /** A manufacturing of the checked order that would finish after its own completion date. */
  final case class LateManufacturingDto(code: String, completionDate: String, plannedCompletion: String)

  /** `POST /planning/orders/check`: whether an order about to be created fits the plan with its work deadline. */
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

  given Codec[PlanningTriggerDto] = deriveCodec
  given Codec[PlanningAttemptRequest] = deriveCodec
  given Codec[CandidateEmployeeDto] = deriveCodec
  given Codec[ScheduledTaskSliceDto] = deriveCodec
  given Codec[DailyScheduleDto] = deriveCodec
  given Codec[DelayedOrderDto] = deriveCodec
  given Codec[DelayedManufacturingDto] = deriveCodec
  given Codec[UnplannedReasonDto] = deriveCodec
  given Codec[UnplannedTaskDto] = deriveCodec
  given Codec[UnplannedOrderDto] = deriveCodec
  given Codec[PlanningWarningDto] = deriveCodec
  given Codec[PlanningDomainErrorDto] = deriveCodec
  given Codec[InProgressPlanningDto] = deriveCodec
  given Codec[PlanningResultDto] = deriveCodec
  given Codec[PlanningRequestDto] = deriveCodec
  given Codec[PlanningStateDto] = deriveCodec
  given Codec[PlanningAttemptResponse] = deriveCodec
  given Codec[OrderSimulationRequest] = deriveCodec
  given Codec[OrderSimulationResponse] = deriveCodec
  given Codec[InducedDelayDto] = deriveCodec
  given Codec[LateManufacturingDto] = deriveCodec
  given Codec[OrderFeasibilityResponse] = deriveCodec
end PlanningDtos
