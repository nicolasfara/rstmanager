package io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled

import java.time.ZonedDateTime

import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.warehouse.domain.Quantity
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingDependencies
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.ScheduledManufacturingError.*
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTask, ScheduledTaskError, ScheduledTaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTask.*

import cats.data.*
import cats.syntax.all.*
import io.github.iltotore.iron.*

/** Lifecycle status a manufacturing can be manually moved to (see [[ScheduledManufacturing.changeStatus]]). */
enum ManufacturingStatus derives CanEqual:
  case NotStarted, InProgress, Paused, Completed

/**
 * Scheduled execution of a manufacturing.
 *
 * State model:
 *   - `NotStartedManufacturing`: no task activity has happened yet.
 *   - `InProgressManufacturing`: at least one task has started.
 *   - `PausedManufacturing`: execution is temporarily halted.
 *   - `CompletedManufacturing`: every task is completed.
 */
enum ScheduledManufacturing(val info: ScheduledManufacturingInfo) derives CanEqual:
  case NotStartedManufacturing(override val info: ScheduledManufacturingInfo) extends ScheduledManufacturing(info)
  case InProgressManufacturing(override val info: ScheduledManufacturingInfo, startedAt: ZonedDateTime) extends ScheduledManufacturing(info)
  case CompletedManufacturing(override val info: ScheduledManufacturingInfo, startedAt: ZonedDateTime, completedAt: ZonedDateTime)
      extends ScheduledManufacturing(info)
  case PausedManufacturing(override val info: ScheduledManufacturingInfo, reason: Option[String], startedAt: ZonedDateTime, pausedAt: ZonedDateTime)
      extends ScheduledManufacturing(info)

  /** Returns the sum of expected duration across all tasks, in minutes. */
  def expectedDuration: TaskDuration = info.tasks.foldMap(_.expectedDuration)

  /** Returns the remaining work across all tasks, in minutes. */
  def remainingDuration: TaskDuration = info.tasks.foldMap(_.remainingDuration)

  /** Returns the total completed work across all tasks, in minutes. */
  def completedDuration: TaskDuration = info.tasks.foldMap(_.completedDuration)

  /** Adds a scheduled task, registering its dependency edges and (optionally) its preferred employee. */
  def addTask(task: ScheduledTask, dependsOn: Set[TaskId], preferredEmployee: Option[EmployeeId]): ScheduledManufacturing =
    val withTask = updateTasks(info.tasks :+ task, info.dependencies.addTaskDependencies(task.taskId, dependsOn))
    preferredEmployee.fold(withTask) { employeeId =>
      withTask.withInfo(withTask.info.copy(taskPreferredEmployees = withTask.info.taskPreferredEmployees.updated(task.id, employeeId)))
    }

  /** Removes a scheduled task if doing so would not leave the manufacturing empty. */
  def removeTask(id: ScheduledTaskId): Either[ScheduledManufacturingError, ScheduledManufacturing] =
    for
      task <- ensureTaskExists(id)
      updatedTasks <- info.tasks.filterNot(_.id == id) match
        case Nil => ManufacturingWithNoTasks.asLeft
        case head :: tail => Right(NonEmptyList(head, tail))
      updatedDependencies = info.dependencies.removeTask(task.taskId)
      newManufacturing = updateTasks(updatedTasks, updatedDependencies)
    yield newManufacturing.withInfo(
      newManufacturing.info.copy(taskPreferredEmployees = newManufacturing.info.taskPreferredEmployees.removed(id)),
    )

  /** Sets (or clears) the free-text description. */
  def withDescription(description: Option[String]): ScheduledManufacturing =
    withInfo(info.copy(description = description))

  /** Changes the work deadline. */
  def withCompletionDate(completionDate: ZonedDateTime): ScheduledManufacturing =
    withInfo(info.copy(completionDate = completionDate))

  /** Sets (or clears) the preferred employee for this manufacturing. */
  def withPreferredEmployee(employeeId: Option[EmployeeId]): ScheduledManufacturing =
    withInfo(info.copy(preferredEmployeeId = employeeId))

  /** Sets (or clears) the preferred employee of one scheduled task, failing when the task does not exist. */
  def withTaskPreferredEmployee(
      taskId: ScheduledTaskId,
      employeeId: Option[EmployeeId],
  ): Either[ScheduledManufacturingError, ScheduledManufacturing] =
    ensureTaskExists(taskId).map { _ =>
      val updated = employeeId.fold(info.taskPreferredEmployees.removed(taskId))(info.taskPreferredEmployees.updated(taskId, _))
      withInfo(info.copy(taskPreferredEmployees = updated))
    }

  /**
   * Replaces the materials. Only the content changes: the lifecycle state and its timestamps are kept, so the materials of a completed manufacturing
   * can still be corrected without reopening it.
   */
  def withMaterials(materials: List[ScheduledMaterial]): ScheduledManufacturing =
    withInfo(info.copy(materials = materials))

  /**
   * The task estimates and material lines of this manufacturing proportionally rescaled from its current multiplier to `newQuantity` (see
   * [[ScheduledManufacturing.rescale]]): the new expected duration of every task, by scheduled task id, and the new material lines (same materials
   * and frozen prices). The materials in `wholeUnitMaterials` (counted in pieces or packs) are then rounded up to a whole unit (see
   * [[ScheduledManufacturing.rescaleWhole]]). Fails with [[ScheduledManufacturingError.CompletedManufacturingQuantityLocked]] for a completed
   * manufacturing, and with [[ScheduledManufacturingError.RescaleOutOfRange]] when a rescaled value leaves its range.
   */
  def rescaledTo(
      newQuantity: Int :| ManufacturingQuantity,
      wholeUnitMaterials: Set[MaterialId],
  ): Either[ScheduledManufacturingError, (Map[ScheduledTaskId, TaskDuration], List[ScheduledMaterial])] =
    val (from, to) = (info.quantity: Int, newQuantity: Int)
    val tasks = info.tasks.toList.traverse { task =>
      val minutes = ScheduledManufacturing.rescale(task.expectedDuration.value.toLong, from, to)
      Option.when(minutes <= Int.MaxValue)(minutes.toInt).flatMap(TaskDuration.option).map(task.id -> _).toRight(RescaleOutOfRange)
    }
    val materials = info.materials.traverse { material =>
      Quantity.option {
        if wholeUnitMaterials.contains(material.materialId) then ScheduledManufacturing.rescaleWhole(material.quantity.value, from, to)
        else ScheduledManufacturing.rescale(material.quantity.value, from, to)
      }
        .map(quantity => material.copy(quantity = quantity))
        .toRight(RescaleOutOfRange)
    }
    this match
      case CompletedManufacturing(_, _, _) => CompletedManufacturingQuantityLocked.asLeft
      case _ => (tasks.map(_.toMap), materials).tupled
  end rescaledTo

  /**
   * Applies a multiplier change: the new `quantity`, the given task estimates (tasks not listed keep theirs) and the new material lines. Only the
   * estimates change: every task keeps its state and completed duration, and the manufacturing keeps its lifecycle state and timestamps.
   */
  def withQuantity(
      quantity: Int :| ManufacturingQuantity,
      taskExpectedDurations: Map[ScheduledTaskId, TaskDuration],
      materials: List[ScheduledMaterial],
  ): ScheduledManufacturing =
    val tasks = info.tasks.map(task => taskExpectedDurations.get(task.id).fold(task)(task.withExpectedDuration))
    withInfo(info.copy(quantity = quantity, tasks = tasks, materials = materials))

  /** Replaces the task dependency graph. */
  def withDependencies(dependencies: ManufacturingDependencies): ScheduledManufacturing =
    withInfo(info.copy(dependencies = dependencies))

  /** Current lifecycle status of the manufacturing. */
  def status: ManufacturingStatus = this match
    case NotStartedManufacturing(_) => ManufacturingStatus.NotStarted
    case InProgressManufacturing(_, _) => ManufacturingStatus.InProgress
    case PausedManufacturing(_, _, _, _) => ManufacturingStatus.Paused
    case CompletedManufacturing(_, _, _) => ManufacturingStatus.Completed

  /**
   * Manually moves the manufacturing to `target` at instant `at`, keeping the domain invariants:
   *   - `NotStarted` / `InProgress` / `Paused` freely interconvert (pausing a not-started manufacturing first starts it);
   *   - `Completed` is only reachable when every task is already completed, otherwise [[ScheduledManufacturingError.CannotCompleteWithOpenTasks]];
   *   - reopening a `Completed` manufacturing returns it to `InProgress`.
   */
  def changeStatus(
      target: ManufacturingStatus,
      reason: Option[String],
      at: ZonedDateTime,
  ): Either[ScheduledManufacturingError, ScheduledManufacturing] =
    val started = getStartedAt(this, at)
    target match
      case ManufacturingStatus.NotStarted => NotStartedManufacturing(info).asRight
      case ManufacturingStatus.InProgress => InProgressManufacturing(info, started).asRight
      case ManufacturingStatus.Paused => PausedManufacturing(info, reason, started, at).asRight
      case ManufacturingStatus.Completed =>
        if areAllTasksCompleted(this) then transitionToCompleted(this, at).asRight
        else ScheduledManufacturingError.CannotCompleteWithOpenTasks.asLeft

  /**
   * Closes the manufacturing at `at`, as when its whole order is completed by hand: every open task is closed (see [[ScheduledTask.closeAt]]) and the
   * manufacturing becomes completed. One that is already completed is unchanged.
   */
  def closeAt(at: ZonedDateTime): ScheduledManufacturing = this match
    case completed: CompletedManufacturing => completed
    case open => CompletedManufacturing(info.copy(tasks = info.tasks.map(_.closeAt(at))), getStartedAt(open, at), at)

  /**
   * The scheduled tasks of this manufacturing that `task` needs before it can be done, directly or transitively (see
   * [[ManufacturingDependencies.transitiveDependenciesOf]]), followed by `task` itself in the manufacturing task order. The dependency graph names
   * catalog tasks, mapped here to their scheduled tasks (one per catalog task); prerequisites not scheduled here are skipped.
   */
  def withPrerequisites(task: ScheduledTask): List[ScheduledTask] =
    val catalogIds = info.dependencies.transitiveDependenciesOf(task.taskId) + task.taskId
    info.tasks.filter(scheduled => scheduled.id == task.id || catalogIds.contains(scheduled.taskId))

  /**
   * Closes at `at` the open tasks among `taskIds` (see [[ScheduledTask.closeAt]]), starting the manufacturing if it had not started and completing it
   * when every task is then completed. Unknown or already completed ids are ignored; when none is left to close, the manufacturing is unchanged.
   */
  def closeTasksAt(taskIds: Set[ScheduledTaskId], at: ZonedDateTime): ScheduledManufacturing =
    val toClose = (task: ScheduledTask) => taskIds.contains(task.id) && !task.isCompleted
    if !info.tasks.exists(toClose) then this
    else
      val tasks = info.tasks.map(task => if toClose(task) then task.closeAt(at) else task)
      promoteWhenAllTasksCompleted(transitionToInProgressIfNeeded(updateTasks(tasks, info.dependencies), at), at)

  /** Whether every task of the manufacturing is completed. */
  def allTasksCompleted: Boolean = areAllTasksCompleted(this)

  /** Advances an in-progress task by the given amount of minutes. */
  def advanceTask(taskId: ScheduledTaskId, duration: TaskDuration, at: ZonedDateTime): Either[ScheduledManufacturingError, ScheduledManufacturing] =
    changeTaskState(taskId, at, _.advanceInProgressTask(duration))

  /** Rolls back progress on an in-progress task. */
  def rollbackTask(taskId: ScheduledTaskId, duration: TaskDuration, at: ZonedDateTime): Either[ScheduledManufacturingError, ScheduledManufacturing] =
    changeTaskState(taskId, at, _.rollbackInProgressTask(duration))

  /** Completes a task and promotes the manufacturing to completed when all tasks are done. */
  def completeTask(taskId: ScheduledTaskId, duration: TaskDuration, at: ZonedDateTime): Either[ScheduledManufacturingError, ScheduledManufacturing] =
    changeTaskState(taskId, at, _.completeTask(duration, at)).map(promoteWhenAllTasksCompleted(_, at))

  /** Sets the absolute completed duration of a task and promotes the manufacturing to completed when all tasks are done. */
  def setTaskProgress(
      taskId: ScheduledTaskId,
      completedDuration: TaskDuration,
      at: ZonedDateTime,
  ): Either[ScheduledManufacturingError, ScheduledManufacturing] =
    changeTaskState(taskId, at, task => task.setProgress(completedDuration, at).asRight).map(promoteWhenAllTasksCompleted(_, at))

  /** Changes the total expected duration of a task and promotes the manufacturing to completed when all tasks are done. */
  def changeTaskExpectedDuration(
      taskId: ScheduledTaskId,
      expectedDuration: TaskDuration,
      at: ZonedDateTime,
  ): Either[ScheduledManufacturingError, ScheduledManufacturing] =
    changeTaskState(taskId, at, task => task.changeExpectedDuration(expectedDuration, at).asRight).map(promoteWhenAllTasksCompleted(_, at))

  /** Reopens a completed task and, if necessary, reopens the manufacturing itself. */
  def revertTaskToInProgress(taskId: ScheduledTaskId, at: ZonedDateTime): Either[ScheduledManufacturingError, ScheduledManufacturing] =
    changeTaskState(taskId, at, _.revertToInProgress)

  private def changeTaskState(
      taskId: ScheduledTaskId,
      at: ZonedDateTime,
      f: ScheduledTask => Either[ScheduledTaskError, ScheduledTask],
  ): Either[ScheduledManufacturingError, ScheduledManufacturing] =
    for
      _ <- ensureTaskExists(taskId)
      updatedTasks <- info.tasks.traverse { task =>
        if task.id == taskId then f(task).leftMap(TaskError.apply)
        else Right(task)
      }
      newManufacturing = updateTasks(updatedTasks, info.dependencies)
    yield transitionToInProgressIfNeeded(newManufacturing, at)

  private def promoteWhenAllTasksCompleted(manufacturing: ScheduledManufacturing, at: ZonedDateTime): ScheduledManufacturing =
    if areAllTasksCompleted(manufacturing) then transitionToCompleted(manufacturing, at) else manufacturing

  private def ensureTaskExists(taskId: ScheduledTaskId): Either[ScheduledManufacturingError, ScheduledTask] =
    info.tasks.find(_.id == taskId) match
      case Some(task) => Right(task)
      case None => TaskIdNotFound(taskId).asLeft

  private def transitionToInProgressIfNeeded(manufacturing: ScheduledManufacturing, at: ZonedDateTime): ScheduledManufacturing =
    manufacturing match
      case NotStartedManufacturing(info) => InProgressManufacturing(info, at)
      case other => other

  private def areAllTasksCompleted(manufacturing: ScheduledManufacturing): Boolean =
    manufacturing.info.tasks.forall {
      case CompletedTask(_, _, _, _, _) => true
      case _ => false
    }

  /** Start instant of a manufacturing that has already started, or `at` for one that is starting now. */
  private def getStartedAt(manufacturing: ScheduledManufacturing, at: ZonedDateTime): ZonedDateTime =
    manufacturing match
      case InProgressManufacturing(_, startedAt) => startedAt
      case PausedManufacturing(_, _, startedAt, _) => startedAt
      case CompletedManufacturing(_, startedAt, _) => startedAt
      case NotStartedManufacturing(_) => at

  /** Completes a manufacturing whose tasks are all completed; one that is already completed keeps its completion instant. */
  private def transitionToCompleted(manufacturing: ScheduledManufacturing, at: ZonedDateTime): ScheduledManufacturing =
    manufacturing match
      case completed: CompletedManufacturing => completed
      case other => CompletedManufacturing(other.info, getStartedAt(other, at), at)

  /** Rebuilds this manufacturing with replaced `info`, preserving its exact lifecycle state and timestamps. */
  private def withInfo(newInfo: ScheduledManufacturingInfo): ScheduledManufacturing = this match
    case NotStartedManufacturing(_) => NotStartedManufacturing(newInfo)
    case InProgressManufacturing(_, startedAt) => InProgressManufacturing(newInfo, startedAt)
    case PausedManufacturing(_, reason, startedAt, paused) => PausedManufacturing(newInfo, reason, startedAt, paused)
    case CompletedManufacturing(_, startedAt, completedAt) => CompletedManufacturing(newInfo, startedAt, completedAt)

  private def updateTasks(
      tasks: NonEmptyList[ScheduledTask],
      deps: ManufacturingDependencies,
  ): ScheduledManufacturing = this match
    case NotStartedManufacturing(info) => NotStartedManufacturing(info.copy(tasks = tasks, dependencies = deps))
    case InProgressManufacturing(info, startedAt) => InProgressManufacturing(info.copy(tasks = tasks, dependencies = deps), startedAt)
    case PausedManufacturing(info, reason, startedAt, pausedAt) =>
      PausedManufacturing(info.copy(tasks = tasks, dependencies = deps), reason, startedAt, pausedAt)
    case CompletedManufacturing(info, startedAt, completedAt) =>
      // A completed manufacturing stays completed, with its original completion instant, while every task is still completed (an estimate corrected
      // after the fact, a task removed); an open task (a reverted or added one) reopens it.
      val updated = info.copy(tasks = tasks, dependencies = deps)
      if tasks.forall(_.isCompleted) then CompletedManufacturing(updated, startedAt, completedAt) else InProgressManufacturing(updated, startedAt)
end ScheduledManufacturing

object ScheduledManufacturing:
  /**
   * Rescales a task estimate (minutes) or a material quantity (thousandths of its unit) from multiplier `from` to multiplier `to`:
   * `value × to / from` rounded half up to a whole minute or thousandth, never below 1 when `value` is positive, so a positive amount never vanishes.
   * Zero stays zero.
   */
  def rescale(value: Long, from: Int, to: Int): Long =
    if value <= 0L || from <= 0 then value else ((2L * value * to + from) / (2L * from)).max(1L)

  /**
   * Rescales a quantity of a material counted in whole units (thousandths of a piece or pack) like [[rescale]], then rounds it up to the next whole
   * unit (a multiple of 1000 thousandths): never a fraction of a piece, and at least one piece when it was positive. Zero stays zero.
   */
  def rescaleWhole(value: Long, from: Int, to: Int): Long =
    val scaled = rescale(value, from, to)
    if scaled <= 0L then scaled else (scaled + 999L) / 1000L * 1000L
