package io.github.nicolasfara.rstmanager.planning

import java.time.ZonedDateTime

import io.github.nicolasfara.rstmanager.hr.domain.DailyHours
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.ScheduledManufacturingId
import io.github.nicolasfara.rstmanager.work.domain.order.OrderId
import io.github.nicolasfara.rstmanager.work.domain.task.TaskDuration
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTaskId

/**
 * Errors produced while computing, deciding, or applying a production plan.
 *
 * Planning errors are structured so the application can build clear user-facing messages without looking up every piece of context again. They
 * include the relevant order, manufacturing, task, date, and capacity values whenever those values are known.
 */
enum PlanningError derives CanEqual:
  /** Returned when an employee assignment is empty or exceeds the employee's available hours. */
  case InvalidEmployeeAssignment(availableHours: DailyHours, assignedDuration: TaskDuration)

  /**
   * Returned when a planned order delay does not actually move completion after the work deadline.
   *
   * `expectedDeliveryDate` is the work deadline and `promisedDeliveryDate` the planned completion: the names predate [[DelayedOrder]]'s and are kept
   * because they are part of the persisted error format.
   */
  case InvalidOrderDelay(orderId: OrderId, expectedDeliveryDate: ZonedDateTime, promisedDeliveryDate: ZonedDateTime)

  /** Returned when a planned manufacturing delay does not actually move completion after the expected date. */
  case InvalidManufacturingDelay(
      orderId: OrderId,
      manufacturingId: ScheduledManufacturingId,
      expectedCompletionDate: ZonedDateTime,
      computedCompletionDate: ZonedDateTime,
  )

  /** Returned when a daily schedule contains no task slices. */
  case EmptyDailySchedule(day: ZonedDateTime)

  /** Returned when a task slice belongs to a different day than its containing daily schedule. */
  case TaskSliceOutsideScheduleDay(scheduleDay: ZonedDateTime, sliceDay: ZonedDateTime)

  /** Returned when a manufacturing cannot complete by its expected date. */
  case ManufacturingDeadlineExceeded(
      orderId: OrderId,
      manufacturingId: ScheduledManufacturingId,
      expectedDate: ZonedDateTime,
      computedDate: ZonedDateTime,
  )

  /**
   * Returned when a terminal validation path needs to reject a task-level planning fact.
   *
   * Normal scheduler output uses [[UnplannedReason]] instead of this error so the planning attempt can still complete.
   */
  case TaskCannotBeScheduled(
      orderId: OrderId,
      manufacturingId: ScheduledManufacturingId,
      taskId: ScheduledTaskId,
      day: ZonedDateTime,
      blockingConstraint: String,
  )

  /** Returned when planning is requested while another planning request is already in progress. */
  case PlanningAlreadyInProgress(requestId: PlanningRequestId)

  /** Returned when an event requires an active planning request. */
  case PlanningMustBeInProgress

  /** Returned when concluding an attempt did not leave it completed or rejected. */
  case PlanningMustBeConcluded
end PlanningError
