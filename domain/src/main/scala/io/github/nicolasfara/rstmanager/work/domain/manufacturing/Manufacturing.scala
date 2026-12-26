package io.github.nicolasfara.rstmanager.work.domain.manufacturing

import java.util.UUID

import io.github.nicolasfara.rstmanager.TextInput
import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.warehouse.domain.Quantity
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }

import cats.data.*
import cats.syntax.all.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.cats.*
import io.github.iltotore.iron.constraint.all.*
import io.github.iltotore.iron.constraint.any.DescribedAs

/** Unique identifier of a catalog manufacturing template: a distinct type, so it cannot be mixed up with the other identifiers. */
opaque type ManufacturingId = UUID

object ManufacturingId:
  /** Wraps an existing UUID. */
  def apply(value: UUID): ManufacturingId = value

  extension (id: ManufacturingId)
    /** The underlying UUID, for persistence and the API. */
    def value: UUID = id

  given CanEqual[ManufacturingId, ManufacturingId] = CanEqual.derived

/** Refined constraint for a non-empty manufacturing code. */
type ManufacturingCode = DescribedAs[Not[Empty], "The manufacturing code cannot be empty"]

/** Refined constraint for a non-empty manufacturing name. */
type ManufacturingName = DescribedAs[Not[Empty], "The manufacturing name cannot be empty"]

/** Refined constraint for a non-empty manufacturing description. */
type ManufacturingDescription = DescribedAs[Not[Empty], "The manufacturing description, if provided, cannot be empty"]

/**
 * A warehouse material a catalog manufacturing consumes for **one** unit of work: scheduling it ×N inside an order proposes `N × quantity`.
 *
 * @param materialId
 *   Warehouse material consumed.
 * @param quantity
 *   Amount used by one unit, in thousandths of the material's unit of measure; [[Manufacturing.createManufacturing]] requires it to be positive.
 */
final case class ManufacturingMaterial(materialId: MaterialId, quantity: Quantity) derives CanEqual

/**
 * Manufacturing catalog template composed of live references to catalog tasks.
 *
 * @param id
 *   Stable manufacturing identifier.
 * @param code
 *   Unique manufacturing code.
 * @param name
 *   Human-readable manufacturing name.
 * @param description
 *   Optional textual description.
 * @param taskIds
 *   Ordered, non-empty list of catalog task ids required by the manufacturing.
 * @param dependencies
 *   Dependency graph between tasks.
 * @param defaultEmployees
 *   Default employee proposed for each task when the manufacturing is scheduled inside an order; keys must reference `taskIds`.
 * @param taskDurations
 *   Per-task override of the effort (in minutes) proposed when the manufacturing is scheduled inside an order; a task without an entry falls back to
 *   the duration declared in the task catalog. Keys must reference `taskIds`.
 * @param materials
 *   Warehouse materials consumed by one unit of the manufacturing, at most one line per material, each with a positive quantity. Whether the
 *   materials exist in the warehouse is checked by the service.
 */
final case class Manufacturing(
    id: ManufacturingId,
    code: String :| ManufacturingCode,
    name: String :| ManufacturingName,
    description: Option[String :| ManufacturingDescription],
    taskIds: NonEmptyList[TaskId],
    dependencies: ManufacturingDependencies,
    defaultEmployees: Map[TaskId, EmployeeId] = Map.empty,
    taskDurations: Map[TaskId, TaskDuration] = Map.empty,
    materials: List[ManufacturingMaterial] = Nil,
):
  /** Expected effort (minutes) for one task: the catalog override if present, otherwise the task's own required duration from the task catalog. */
  def durationForTask(taskId: TaskId, catalogDuration: TaskDuration): TaskDuration = taskDurations.getOrElse(taskId, catalogDuration)

object Manufacturing:
  /**
   * Creates a catalog manufacturing from raw values and validated task dependency edges. Surrounding blanks are dropped: a blank code or name is
   * rejected, a blank description becomes absent.
   */
  def createManufacturing(
      id: ManufacturingId,
      code: String,
      name: String,
      description: Option[String],
      taskIds: List[TaskId],
      dependencies: ManufacturingDependencies,
      defaultEmployees: Map[TaskId, EmployeeId],
      taskDurations: Map[TaskId, Int],
      materials: List[ManufacturingMaterial],
  ): ValidatedNec[String, Manufacturing] =
    (
      Validated.validNec(id),
      TextInput.trimmed(code).refineValidatedNec[ManufacturingCode],
      TextInput.trimmed(name).refineValidatedNec[ManufacturingName],
      TextInput.normalized(description).traverse(_.refineValidatedNec[ManufacturingDescription]),
      validateTaskIds(taskIds),
      validateDependencies(taskIds, dependencies),
      validateDefaultEmployees(taskIds, defaultEmployees),
      validateTaskDurations(taskIds, taskDurations),
      validateMaterials(materials),
    ).mapN(Manufacturing(_, _, _, _, _, _, _, _, _))

  private def validateTaskIds(taskIds: List[TaskId]): ValidatedNec[String, NonEmptyList[TaskId]] =
    val duplicateIds = taskIds.groupBy(identity).collect { case (id, ids) if ids.size > 1 => id }.toList
    (
      NonEmptyList.fromList(taskIds).toValidNec("Empty task collection provided. At least one task is required by the manufacturing"),
      if duplicateIds.isEmpty then ().validNec else s"Duplicate task ids are not allowed: ${duplicateIds.mkString(", ")}".invalidNec,
    ).mapN((ids, _) => ids)

  private def validateDependencies(taskIds: List[TaskId], dependencies: ManufacturingDependencies): ValidatedNec[String, ManufacturingDependencies] =
    val allowed = taskIds.toSet
    val outside = dependencies.toEdgePairs.flatMap((task, dependsOn) => List(task, dependsOn)).filterNot(allowed.contains).distinct
    (
      if outside.isEmpty then ().validNec
      else s"Dependencies reference task ids that are not part of this manufacturing: ${outside.mkString(", ")}".invalidNec,
      if dependencies.hasCycle then "Manufacturing dependencies cannot contain cycles.".invalidNec else ().validNec,
    ).mapN((_, _) => dependencies)

  private def validateDefaultEmployees(
      taskIds: List[TaskId],
      defaultEmployees: Map[TaskId, EmployeeId],
  ): ValidatedNec[String, Map[TaskId, EmployeeId]] =
    val allowed = taskIds.toSet
    val outside = defaultEmployees.keys.filterNot(allowed.contains).toList
    if outside.isEmpty then defaultEmployees.validNec
    else s"Default employees reference task ids that are not part of this manufacturing: ${outside.mkString(", ")}".invalidNec

  private def validateTaskDurations(
      taskIds: List[TaskId],
      taskDurations: Map[TaskId, Int],
  ): ValidatedNec[String, Map[TaskId, TaskDuration]] =
    val allowed = taskIds.toSet
    val outside = taskDurations.keys.filterNot(allowed.contains).toList
    val membership =
      if outside.isEmpty then ().validNec
      else s"Task duration overrides reference task ids that are not part of this manufacturing: ${outside.mkString(", ")}".invalidNec
    val refined = taskDurations.toList.traverse { case (taskId, minutes) => TaskDuration.validatedNec(minutes).map(taskId -> _) }.map(_.toMap)
    (membership, refined).mapN((_, durationMap) => durationMap)

  /** Each material appears in one line only (its quantity is the total per unit) and every quantity is positive. */
  private def validateMaterials(materials: List[ManufacturingMaterial]): ValidatedNec[String, List[ManufacturingMaterial]] =
    val repeated = materials.groupBy(_.materialId).collect { case (id, lines) if lines.size > 1 => id.value.toString }.toList.sorted
    val zero = materials.filter(_.quantity.value <= 0L).map(_.materialId.value.toString).distinct.sorted
    (
      if repeated.isEmpty then ().validNec
      else s"Materials must appear in one line only (with the total quantity per unit): ${repeated.mkString(", ")}".invalidNec,
      if zero.isEmpty then ().validNec else s"Material quantities must be positive: ${zero.mkString(", ")}".invalidNec,
    ).mapN((_, _) => materials)
end Manufacturing
