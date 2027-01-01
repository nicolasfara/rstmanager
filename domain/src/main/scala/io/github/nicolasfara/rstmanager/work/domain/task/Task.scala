package io.github.nicolasfara.rstmanager.work.domain.task

import java.util.UUID

import io.github.nicolasfara.rstmanager.TextInput
import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId

import cats.Monoid
import cats.data.*
import cats.syntax.all.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.cats.*
import io.github.iltotore.iron.constraint.all.*

/** Unique identifier of a catalog task: a distinct type, so it cannot be mixed up with the other identifiers. */
opaque type TaskId = UUID

object TaskId:
  /** Wraps an existing UUID. */
  def apply(value: UUID): TaskId = value

  extension (id: TaskId)
    /** The underlying UUID, for persistence and the API. */
    def value: UUID = id

  given CanEqual[TaskId, TaskId] = CanEqual.derived

/** Refined constraint for a non-empty task name. */
type TaskName = DescribedAs[Not[Empty], "Il nome della task non può essere vuoto"]

/** Refined constraint for a non-empty task description. */
type TaskDescription = DescribedAs[Not[Empty], "La descrizione della task, se indicata, non può essere vuota"]

/** Estimated duration of a task, expressed in total minutes. */
type TaskDuration = TaskDuration.T

/**
 * Refined type companion for `TaskDuration` (total minutes), including arithmetic helpers and a `Monoid` instance.
 *
 * Addition saturates at `Int.MaxValue` instead of overflowing: durations have no upper bound, so summing two very large ones (a typo through the API)
 * must never throw inside a fold or the planner. Saturating addition of non-negative values is still associative and commutative, with `0` as
 * identity.
 */
object TaskDuration extends RefinedType[Int, Positive0]:
  given Monoid[TaskDuration] with
    def empty: TaskDuration = TaskDuration(0)
    def combine(x: TaskDuration, y: TaskDuration): TaskDuration = x + y
  extension (value: TaskDuration)
    /** `value + other`, saturating at `Int.MaxValue`. */
    def +(other: TaskDuration): TaskDuration = TaskDuration.applyUnsafe(math.min(value.value.toLong + other.value, Int.MaxValue.toLong).toInt)
    def -(other: TaskDuration): Int = value.value - other.value

/**
 * Immutable task definition used inside manufacturings.
 *
 * @param id
 *   Stable task identifier.
 * @param name
 *   Human-readable task name.
 * @param taskDescription
 *   Optional task description.
 * @param requiredDuration
 *   Estimated effort required to complete the task, in total minutes.
 * @param defaultEmployeeId
 *   Default employee proposed for this task when it is added to a manufacturing or an order; overridable at both steps.
 */
final case class Task(
    id: TaskId,
    name: String :| TaskName,
    taskDescription: Option[String :| TaskDescription],
    requiredDuration: TaskDuration,
    defaultEmployeeId: Option[EmployeeId] = None,
)

object Task:
  /**
   * Creates a `Task` from raw values after applying refined validation: surrounding blanks are dropped, so a blank name is rejected and a blank
   * description becomes absent.
   *
   * @param id
   *   Task identifier.
   * @param name
   *   Raw task name.
   * @param description
   *   Optional raw description.
   * @param requiredMinutes
   *   Raw task effort in total minutes.
   * @param defaultEmployeeId
   *   Optional default employee proposed for this task.
   */
  def createTask(
      id: TaskId,
      name: String,
      description: Option[String],
      requiredMinutes: Int,
      defaultEmployeeId: Option[EmployeeId],
  ): ValidatedNec[String, Task] =
    (
      Validated.validNec(id),
      TextInput.trimmed(name).refineValidatedNec[TaskName],
      TextInput.normalized(description).traverse(_.refineValidatedNec[TaskDescription]),
      TaskDuration.validatedNec(requiredMinutes),
      Validated.validNec(defaultEmployeeId),
    ).mapN(Task.apply)
end Task
