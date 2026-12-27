package io.github.nicolasfara.rstmanager.work.domain.order.events

import java.time.ZonedDateTime

import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingDependencies
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.{
  ManufacturingQuantity,
  ManufacturingStatus,
  ScheduledManufacturing,
  ScheduledManufacturingId,
  ScheduledMaterial,
}
import io.github.nicolasfara.rstmanager.work.domain.order.{ CancellationReason, OrderData, OrderDependencies, OrderPriority, SuspensionReason }
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTask, ScheduledTaskId }

import cats.data.NonEmptyList
import io.github.iltotore.iron.*

/**
 * Domain events emitted by the `Order` aggregate.
 *
 * The enum includes both order-level lifecycle events and task/manufacturing events that are persisted through the aggregate root.
 *
 * Every timestamp the fold needs must come from an event, never from the clock, so replaying a stream always rebuilds the same state. The task-level
 * events carry it as `occurredOn`; it is optional only because events persisted before it existed lack it (the fold then falls back to the order
 * creation date, which is deterministic).
 */
enum OrderEvent derives CanEqual:
  /** The order has been created with its initial data. */
  case OrderCreated(orderData: OrderData, promisedDeliveryDate: ZonedDateTime)

  /** The order has been cancelled. */
  case OrderCancelled(cancelledOn: ZonedDateTime, reason: Option[String :| CancellationReason])

  /** The order has been temporarily suspended. */
  case OrderSuspended(suspendedOn: ZonedDateTime, reason: Option[String :| SuspensionReason])

  /** A suspended order was resumed, or a cancelled or completed order was reopened. */
  case OrderReactivated(reactivatedOn: ZonedDateTime)

  /** The order has been completed. */
  case OrderCompleted(completionDate: ZonedDateTime)

  /** The order has been delivered to the customer. */
  case OrderDelivered(deliveredOn: ZonedDateTime)

  /** The work-completion deadline has changed. */
  case OrderPromisedDeliveryDateChanged(newPromisedDeliveryDate: ZonedDateTime, changedOn: ZonedDateTime)

  /** The order priority has changed. */
  case OrderPriorityChanged(newPriority: OrderPriority, changedOn: ZonedDateTime)

  /** The order description has changed. */
  case OrderDescriptionChanged(newDescription: Option[String], changedOn: ZonedDateTime)

  /** A manufacturing has been added to the order. */
  case ManufacturingAdded(manufacturing: ScheduledManufacturing, addedOn: ZonedDateTime)

  /** A manufacturing has been removed from the order. */
  case ManufacturingRemoved(manufacturingId: ScheduledManufacturingId, removedOn: ZonedDateTime)

  /** A manufacturing's description has changed. */
  case ManufacturingDescriptionChanged(manufacturingId: ScheduledManufacturingId, newDescription: Option[String], changedOn: ZonedDateTime)

  /** A manufacturing's work deadline has changed. */
  case ManufacturingCompletionDateChanged(manufacturingId: ScheduledManufacturingId, newCompletionDate: ZonedDateTime, changedOn: ZonedDateTime)

  /** The preferred employee for a manufacturing has been set or cleared. */
  case ManufacturingPreferredEmployeeChanged(manufacturingId: ScheduledManufacturingId, employeeId: Option[EmployeeId], changedOn: ZonedDateTime)

  /** The preferred employee of a task within a manufacturing has been set or cleared. */
  case ManufacturingTaskPreferredEmployeeChanged(
      manufacturingId: ScheduledManufacturingId,
      taskId: ScheduledTaskId,
      employeeId: Option[EmployeeId],
      changedOn: ZonedDateTime,
  )

  /** A manufacturing has been manually moved to a new lifecycle status. */
  case ManufacturingStatusChanged(
      manufacturingId: ScheduledManufacturingId,
      newStatus: ManufacturingStatus,
      reason: Option[String],
      changedOn: ZonedDateTime,
  )

  /** A task has been added to a manufacturing, optionally with a preferred employee for the planner. */
  case ManufacturingTaskAdded(
      manufacturingId: ScheduledManufacturingId,
      task: ScheduledTask,
      dependsOn: List[TaskId],
      addedOn: ZonedDateTime,
      preferredEmployeeId: Option[EmployeeId] = None,
  )

  /** A task has been removed from a manufacturing. */
  case ManufacturingTaskRemoved(manufacturingId: ScheduledManufacturingId, taskId: ScheduledTaskId, removedOn: ZonedDateTime)

  /** Legacy: progress on a task within a manufacturing has been advanced. No longer emitted; kept so old streams still decode and fold. */
  case ManufacturingTaskAdvanced(manufacturingId: ScheduledManufacturingId, taskId: ScheduledTaskId, advancedBy: TaskDuration)

  /** Legacy: progress on a task within a manufacturing has been rolled back. No longer emitted; kept so old streams still decode and fold. */
  case ManufacturingTaskRolledBack(manufacturingId: ScheduledManufacturingId, taskId: ScheduledTaskId, deAdvancedBy: TaskDuration)

  /** The absolute progress (completed minutes) of a task within a manufacturing has been set. */
  case ManufacturingTaskProgressSet(
      manufacturingId: ScheduledManufacturingId,
      taskId: ScheduledTaskId,
      completedDuration: TaskDuration,
      occurredOn: Option[ZonedDateTime] = None,
  )

  /** The total expected duration of a task within a manufacturing has been changed. */
  case ManufacturingTaskExpectedHoursChanged(
      manufacturingId: ScheduledManufacturingId,
      taskId: ScheduledTaskId,
      expectedDuration: TaskDuration,
      occurredOn: Option[ZonedDateTime] = None,
  )

  /** A task within a manufacturing has been completed. */
  case ManufacturingTaskCompleted(
      manufacturingId: ScheduledManufacturingId,
      taskId: ScheduledTaskId,
      withDuration: TaskDuration,
      occurredOn: Option[ZonedDateTime] = None,
  )

  /** A completed task within a manufacturing has been reopened. */
  case ManufacturingTaskReverted(manufacturingId: ScheduledManufacturingId, taskId: ScheduledTaskId, occurredOn: Option[ZonedDateTime] = None)

  /** The dependency graph between the order manufacturings has been replaced. */
  case ManufacturingDependenciesChanged(dependencies: OrderDependencies, changedOn: ZonedDateTime)

  /** The task dependency graph of a manufacturing has been replaced. */
  case TaskDependenciesChanged(manufacturingId: ScheduledManufacturingId, dependencies: ManufacturingDependencies, changedOn: ZonedDateTime)

  /** The materials of a manufacturing have been replaced; each line carries the customer price frozen when it was added. */
  case ManufacturingMaterialsChanged(manufacturingId: ScheduledManufacturingId, materials: List[ScheduledMaterial], changedOn: ZonedDateTime)

  /** The customer delivery date of the order (the baseline for delay decisions) has changed. */
  case OrderDeliveryDateChanged(newDeliveryDate: ZonedDateTime, changedOn: ZonedDateTime)

  /**
   * The multiplier ×N of a manufacturing has changed. The event records the outcome of the proportional rescale decided at that time: the new
   * expected duration of each task (by scheduled task id) and the new material lines. Task progress and states are untouched.
   */
  case ManufacturingQuantityChanged(
      manufacturingId: ScheduledManufacturingId,
      newQuantity: Int :| ManufacturingQuantity,
      taskExpectedDurations: Map[ScheduledTaskId, TaskDuration],
      materials: List[ScheduledMaterial],
      changedOn: ZonedDateTime,
  )

  /**
   * The order has been completed by hand, closing at `completionDate` every manufacturing and task still open. Reopening the order restores them as
   * they were before. Unlike [[OrderCompleted]] (the automatic completion once all the work is done, and every completion persisted before this event
   * existed), it changes the order content.
   */
  case OrderCompletedWithWork(completionDate: ZonedDateTime)

  /**
   * A manufacturing has been completed by hand at `completedOn` together with every task still open (see [[ScheduledManufacturing.closeAt]]). Unlike
   * [[ManufacturingStatusChanged]] to `Completed`, which requires every task to be completed already, it closes the open tasks too.
   */
  case ManufacturingCompletedWithTasks(manufacturingId: ScheduledManufacturingId, completedOn: ZonedDateTime)

  /**
   * Some tasks of a manufacturing have been completed by hand at `completedOn` (see [[ScheduledTask.closeAt]]): a task together with every open task
   * it depends on, directly or transitively. `taskIds` lists them as decided, so replay never walks the dependency graph again; ids no longer in the
   * manufacturing, or already completed, are skipped. The manufacturing is completed when every task is then completed.
   */
  case ManufacturingTasksCompleted(manufacturingId: ScheduledManufacturingId, taskIds: NonEmptyList[ScheduledTaskId], completedOn: ZonedDateTime)
end OrderEvent
