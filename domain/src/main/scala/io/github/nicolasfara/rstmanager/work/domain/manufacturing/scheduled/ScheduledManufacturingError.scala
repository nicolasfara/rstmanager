package io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled

import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTaskError, ScheduledTaskId }

/** Errors raised while updating a scheduled manufacturing. */
enum ScheduledManufacturingError derives CanEqual:
  case TaskError(error: ScheduledTaskError)
  case TaskIdNotFound(id: ScheduledTaskId)
  case ManufacturingWithNoTasks
  case CannotCompleteWithOpenTasks

  /** Rescaling the manufacturing to a new multiplier would take a task estimate or a material quantity out of its range. */
  case RescaleOutOfRange

  /** The multiplier of a completed manufacturing cannot change: its work is done, so its estimates and materials are final. */
  case CompletedManufacturingQuantityLocked
