package io.github.nicolasfara.rstmanager.work.domain.order

import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.{ ScheduledManufacturingError, ScheduledManufacturingId }
import io.github.nicolasfara.rstmanager.work.domain.task.TaskId
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTaskId

/** Errors raised while deciding or applying `Order` operations. */
enum OrderError derives CanEqual:
  case OrderAlreadyCreated
  case OrderMustBeInProgress
  case OrderMustBeSuspended
  case OrderMustBeCompleted
  case OrderMustBeCancelled
  case OrderMustBeDelivered
  case OrderMustBeInProgressOrPaused
  case OrderAlreadyCancelled
  case NoSuchOrder
  case OnlyCancelledOrCompletedOrdersCanBeReopened
  case ManufacturingNotFound(manufacturingId: ScheduledManufacturingId)

  /** The manufacturing is already completed: completing it with its tasks would change nothing. */
  case ManufacturingAlreadyCompleted(manufacturingId: ScheduledManufacturingId)

  /** The task is already completed: completing it with its prerequisites would change nothing. */
  case TaskAlreadyCompleted(manufacturingId: ScheduledManufacturingId, taskId: ScheduledTaskId)

  case ManufacturingError(error: ScheduledManufacturingError)
  case UnknownManufacturingInDependencies(manufacturingIds: Set[ScheduledManufacturingId])
  case ManufacturingDependencyCycle(cycle: Set[ScheduledManufacturingId])
  case UnknownTaskInDependencies(manufacturingId: ScheduledManufacturingId, taskIds: Set[TaskId])
  case TaskDependencyCycle(manufacturingId: ScheduledManufacturingId, cycle: Set[TaskId])
  case DuplicateManufacturingIds(manufacturingIds: Set[ScheduledManufacturingId])
  case DuplicateTaskIds(taskIds: Set[ScheduledTaskId])
  case CannotRemoveLastManufacturing
  case OrderIdMismatch
  case RepeatedCatalogTasks(manufacturingId: ScheduledManufacturingId, taskIds: Set[TaskId])

  /** The material lines of a manufacturing list these materials more than once: each material is one line, with its total quantity. */
  case DuplicateMaterials(manufacturingId: ScheduledManufacturingId, materialIds: Set[MaterialId])

  /** The material lines of a manufacturing give these materials a zero quantity: a material that is not used is removed instead. */
  case NonPositiveMaterialQuantity(manufacturingId: ScheduledManufacturingId, materialIds: Set[MaterialId])
end OrderError
