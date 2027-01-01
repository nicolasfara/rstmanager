package io.github.nicolasfara.rstmanager.work.service

import java.time.ZonedDateTime
import java.util.UUID

import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.service.http.RequestParsing.{ normalizeKind, parseDateTime as parseDate }
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingDependencies
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingDependencies.*
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.*
import io.github.nicolasfara.rstmanager.work.domain.order.*
import io.github.nicolasfara.rstmanager.work.domain.order.OrderDependencies.*
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTask, ScheduledTaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTask.*

import cats.data.ValidatedNec
import cats.syntax.all.*
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec
import io.github.iltotore.iron.*
import io.github.iltotore.iron.cats.*
import sttp.tapir.Schema

/** The edit requests of the order API (header, manufacturing, dependencies, tasks, transitions), each turned into [[OrderService.Command]]s. */
object OrderCommandDtos:
  import OrderManufacturingDtos.{ ManufacturingDependencyDto, TaskDependencyDto, given }

  /**
   * Edit of the order header: its priority, work deadline (`promisedDeliveryDate`), description and/or customer delivery date (`deliveryDate`,
   * ISO-8601 date-time like at creation). Every field is optional; a missing one is left unchanged.
   */
  final case class OrderUpdateRequest(
      priority: Option[String],
      promisedDeliveryDate: Option[String],
      description: Option[String] = None,
      deliveryDate: Option[String] = None,
  ):
    def toCommands: ValidatedNec[String, List[OrderService.Command]] =
      (
        priority.traverse(priorityToDomain(_, "priority")),
        promisedDeliveryDate.traverse(parseDate(_, "promisedDeliveryDate")),
        deliveryDate.traverse(parseDate(_, "deliveryDate")),
      ).mapN { (parsedPriority, parsedDate, parsedDeliveryDate) =>
        parsedPriority.map(OrderService.Command.ChangePriority.apply).toList ++
          parsedDate.map(OrderService.Command.UpdatePromisedDeliveryDate.apply).toList ++
          description.map(d => OrderService.Command.ChangeDescription(normalizeText(d))).toList ++
          parsedDeliveryDate.map(OrderService.Command.UpdateDeliveryDate.apply).toList
      }

  object OrderUpdateRequest:
    val example: OrderUpdateRequest =
      OrderUpdateRequest(
        Some("urgent"),
        Some("2026-06-24T17:00:00.000Z"),
        Some("Priorità rivista dopo il sopralluogo"),
        Some("2026-06-26T17:00:00.000Z"),
      )

  /**
   * Recalibration of a manufacturing: its multiplier ×N (`quantity`, 1 to 999), description, work deadline and/or lifecycle status. A new `quantity`
   * proportionally rescales the task estimates and the material quantities (see `Order.changeManufacturingQuantity`). Command order:
   *   - a `status` other than `completed` goes first: the multiplier of a completed manufacturing is locked, so reopening it (or pausing it) must
   *     happen before the rescale of the same request;
   *   - then the `quantity`, so the description and deadline changes apply to the rescaled manufacturing;
   *   - a `completed` status goes last, after the rescale, so the manufacturing is completed with its final estimates.
   *
   * `wholeUnitMaterials` are the materials of the manufacturing counted in whole units (see [[MaterialCatalog.wholeUnitMaterials]]): the rescale
   * rounds them up to a whole unit.
   */
  final case class ManufacturingUpdateRequest(
      description: Option[String],
      completionDate: Option[String],
      status: Option[String],
      reason: Option[String],
      quantity: Option[Int] = None,
  ):
    def toCommands(rawManufacturingId: UUID, wholeUnitMaterials: Set[MaterialId]): ValidatedNec[String, List[OrderService.Command]] =
      val manufacturingId = ScheduledManufacturingId(rawManufacturingId)
      (
        quantity.traverse(_.refineValidatedNec[ManufacturingQuantity].leftMap(_.map(message => s"quantity: $message"))),
        completionDate.traverse(parseDate(_, "completionDate")),
        status.traverse(manufacturingStatusToDomain),
      ).mapN { (parsedQuantity, parsedCompletionDate, parsedStatus) =>
        val statusChange =
          parsedStatus.map(s => OrderService.Command.ChangeManufacturingStatus(manufacturingId, s, reason.flatMap(r => normalizeText(r)))).toList
        val (statusFirst, statusLast) = if parsedStatus.contains(ManufacturingStatus.Completed) then (Nil, statusChange) else (statusChange, Nil)
        statusFirst ++
          parsedQuantity.map(OrderService.Command.ChangeManufacturingQuantity(manufacturingId, _, wholeUnitMaterials)).toList ++
          description.map(d => OrderService.Command.ChangeManufacturingDescription(manufacturingId, normalizeText(d))).toList ++
          parsedCompletionDate.map(date => OrderService.Command.ChangeManufacturingCompletionDate(manufacturingId, date)).toList ++
          statusLast
      }
  end ManufacturingUpdateRequest

  object ManufacturingUpdateRequest:
    val example: ManufacturingUpdateRequest =
      ManufacturingUpdateRequest(Some("Serramenti in alluminio"), Some("2026-06-20T17:00:00.000Z"), Some("in_progress"), None, Some(2))

  /** Replaces the dependency graph between the order manufacturings. */
  final case class OrderDependenciesUpdateRequest(dependencies: List[ManufacturingDependencyDto]):
    def toCommand: ValidatedNec[String, OrderService.Command] =
      val graph = dependencies.foldLeft(OrderDependencies.empty) { (current, dependency) =>
        current.addManufacturingDependencies(
          ScheduledManufacturingId(dependency.manufacturingId),
          dependency.dependsOn.map(ScheduledManufacturingId(_)).toSet,
        )
      }
      if graph.hasCycle then "dependencies: le dipendenze non devono formare un ciclo.".invalidNec
      else OrderService.Command.ChangeManufacturingDependencies(graph).validNec

  object OrderDependenciesUpdateRequest:
    val example: OrderDependenciesUpdateRequest = OrderDependenciesUpdateRequest(List(ManufacturingDependencyDto.example))

  /** Replaces the task dependency graph of a manufacturing. */
  final case class TaskDependenciesUpdateRequest(dependencies: List[TaskDependencyDto]):
    def toCommand(manufacturingId: UUID): ValidatedNec[String, OrderService.Command] =
      val graph = dependencies.foldLeft(ManufacturingDependencies()) { (current, dependency) =>
        current.addTaskDependencies(TaskId(dependency.taskId), dependency.dependsOn.map(TaskId(_)).toSet)
      }
      if graph.hasCycle then "dependencies: le dipendenze non devono formare un ciclo.".invalidNec
      else OrderService.Command.ChangeTaskDependencies(ScheduledManufacturingId(manufacturingId), graph).validNec

  object TaskDependenciesUpdateRequest:
    val example: TaskDependenciesUpdateRequest = TaskDependenciesUpdateRequest(List(TaskDependencyDto.example))

  /** Adds a new scheduled task (referencing a catalog task) to a manufacturing, optionally with a preferred employee. */
  final case class AddTaskRequest(taskId: UUID, expectedMinutes: Int, dependsOn: List[UUID], preferredEmployeeId: Option[UUID] = None):
    def toCommand(manufacturingId: UUID, taskInstanceId: UUID): ValidatedNec[String, OrderService.Command] =
      ScheduledTask.createScheduledTask(ScheduledTaskId(taskInstanceId), TaskId(taskId), expectedMinutes).map { task =>
        OrderService.Command.AddManufacturingTask(
          ScheduledManufacturingId(manufacturingId),
          task,
          dependsOn.map(TaskId(_)),
          preferredEmployeeId.map(EmployeeId(_)),
        )
      }

  object AddTaskRequest:
    val example: AddTaskRequest =
      AddTaskRequest(UUID.fromString("00000000-0000-0000-0000-000000000301").nn, 480, Nil)

  final case class TransitionRequest(action: String, reason: Option[String]):
    def toCommand: ValidatedNec[String, OrderService.Command] =
      normalizeKind(action) match
        case "suspend" => reason.traverse(_.refineValidatedNec[SuspensionReason]).map(OrderService.Command.Suspend.apply)
        case "reactivate" => OrderService.Command.Reactivate.validNec
        case "complete" => OrderService.Command.Complete.validNec
        case "deliver" => OrderService.Command.Deliver.validNec
        case "reopen" => OrderService.Command.Reopen.validNec
        case other => s"action '$other' non è un valore ammesso: usa suspend, reactivate, complete, deliver oppure reopen.".invalidNec

  object TransitionRequest:
    val example: TransitionRequest = TransitionRequest("suspend", Some("Waiting for material"))

  /** Recalibration of a single scheduled task instance: its completed minutes (progress) and/or its total expected minutes. */
  final case class TaskProgressUpdateRequest(completedMinutes: Option[Int], expectedMinutes: Option[Int]):
    def toCommands(manufacturingId: UUID, taskId: UUID): ValidatedNec[String, List[OrderService.Command]] =
      (
        expectedMinutes.traverse(validateExpectedMinutes),
        completedMinutes.traverse(h => TaskDuration.validatedNec(h).leftMap(_.map(m => s"completedMinutes $m"))),
      ).mapN { (expected, completed) =>
        // Apply the new total first so the progress is re-derived against it.
        val (manufacturing, task) = (ScheduledManufacturingId(manufacturingId), ScheduledTaskId(taskId))
        expected.map(OrderService.Command.ChangeTaskExpectedHours(manufacturing, task, _)).toList ++
          completed.map(OrderService.Command.SetTaskProgress(manufacturing, task, _)).toList
      }

    private def validateExpectedMinutes(minutes: Int): ValidatedNec[String, TaskDuration] =
      if minutes < 1 then "expectedMinutes: la durata prevista deve essere di almeno 1 minuto.".invalidNec
      else TaskDuration.validatedNec(minutes).leftMap(_.map(m => s"expectedMinutes $m"))

  object TaskProgressUpdateRequest:
    val example: TaskProgressUpdateRequest = TaskProgressUpdateRequest(Some(360), Some(720))

  final case class SetPreferredEmployeeRequest(employeeId: Option[UUID]):
    def toCommand(manufacturingId: UUID): OrderService.Command =
      OrderService.Command.SetPreferredEmployee(ScheduledManufacturingId(manufacturingId), employeeId.map(EmployeeId(_)))

    def toTaskCommand(manufacturingId: UUID, taskId: UUID): OrderService.Command =
      OrderService.Command.SetTaskPreferredEmployee(ScheduledManufacturingId(manufacturingId), ScheduledTaskId(taskId), employeeId.map(EmployeeId(_)))

  object SetPreferredEmployeeRequest:
    val example: SetPreferredEmployeeRequest = SetPreferredEmployeeRequest(None)

  private[service] def priorityToDomain(value: String, path: String): ValidatedNec[String, OrderPriority] =
    normalizeKind(value) match
      case "normal" => OrderPriority.Normal.validNec
      case "urgent" => OrderPriority.Urgent.validNec
      case other => s"$path '$other' non è un valore ammesso: usa normal oppure urgent.".invalidNec

  private def manufacturingStatusToDomain(value: String): ValidatedNec[String, ManufacturingStatus] =
    normalizeKind(value) match
      case "not_started" | "notstarted" => ManufacturingStatus.NotStarted.validNec
      case "in_progress" | "inprogress" => ManufacturingStatus.InProgress.validNec
      case "paused" => ManufacturingStatus.Paused.validNec
      case "completed" => ManufacturingStatus.Completed.validNec
      case other => s"status '$other' non è un valore ammesso: usa not_started, in_progress, paused oppure completed.".invalidNec

  /** Trims free text and collapses blank strings to `None`, so an empty value clears the field. */
  private def normalizeText(value: String): Option[String] = Some(value.trim.nn).filter(_.nonEmpty)

  given Codec[OrderUpdateRequest] = deriveCodec
  given Codec[ManufacturingUpdateRequest] = deriveCodec
  given Codec[OrderDependenciesUpdateRequest] = deriveCodec
  given Codec[TaskDependenciesUpdateRequest] = deriveCodec
  given Codec[AddTaskRequest] = deriveCodec
  given Codec[TransitionRequest] = deriveCodec
  given Codec[TaskProgressUpdateRequest] = deriveCodec
  given Codec[SetPreferredEmployeeRequest] = deriveCodec

  given Schema[OrderUpdateRequest] = Schema.derived
  given Schema[ManufacturingUpdateRequest] = Schema.derived
  given Schema[OrderDependenciesUpdateRequest] = Schema.derived
  given Schema[TaskDependenciesUpdateRequest] = Schema.derived
  given Schema[AddTaskRequest] = Schema.derived
  given Schema[TransitionRequest] = Schema.derived
  given Schema[TaskProgressUpdateRequest] = Schema.derived
  given Schema[SetPreferredEmployeeRequest] = Schema.derived
end OrderCommandDtos
