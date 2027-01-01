package io.github.nicolasfara.rstmanager.work.service

import java.time.ZonedDateTime
import java.util.UUID

import io.github.nicolasfara.rstmanager.api.WorkDtos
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
import io.github.iltotore.iron.*
import io.github.iltotore.iron.cats.*
import sttp.tapir.Schema

/** The edit requests of the order API (header, manufacturing, dependencies, tasks, transitions), each turned into [[OrderService.Command]]s. */
object OrderCommandDtos:
  export io.github.nicolasfara.rstmanager.api.WorkDtos.{
    AddTaskRequest,
    ManufacturingUpdateRequest,
    OrderDependenciesUpdateRequest,
    OrderUpdateRequest,
    SetPreferredEmployeeRequest,
    TaskDependenciesUpdateRequest,
    TaskProgressUpdateRequest,
    TransitionRequest,
  }

  import OrderManufacturingDtos.{ ManufacturingDependencyDto, TaskDependencyDto, given }

  /**
   * Edit of the order header: its priority, work deadline (`promisedDeliveryDate`), description and/or customer delivery date (`deliveryDate`,
   * ISO-8601 date-time like at creation). Every field is optional; a missing one is left unchanged.
   */
  given orderUpdateRequestOps: AnyRef with
    extension (dto: OrderUpdateRequest)
      def toCommands: ValidatedNec[String, List[OrderService.Command]] =
        import dto.*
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

  given orderUpdateRequestCompanionOps: AnyRef with
    extension (companion: WorkDtos.OrderUpdateRequest.type)
      def example: OrderUpdateRequest =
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
  given manufacturingUpdateRequestOps: AnyRef with
    extension (dto: ManufacturingUpdateRequest)
      def toCommands(rawManufacturingId: UUID, wholeUnitMaterials: Set[MaterialId]): ValidatedNec[String, List[OrderService.Command]] =
        import dto.*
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

  given manufacturingUpdateRequestCompanionOps: AnyRef with
    extension (companion: WorkDtos.ManufacturingUpdateRequest.type)
      def example: ManufacturingUpdateRequest =
        ManufacturingUpdateRequest(Some("Serramenti in alluminio"), Some("2026-06-20T17:00:00.000Z"), Some("in_progress"), None, Some(2))

  /** Replaces the dependency graph between the order manufacturings. */
  given orderDependenciesUpdateRequestOps: AnyRef with
    extension (dto: OrderDependenciesUpdateRequest)
      def toCommand: ValidatedNec[String, OrderService.Command] =
        import dto.*
        val graph = dependencies.foldLeft(OrderDependencies.empty) { (current, dependency) =>
          current.addManufacturingDependencies(
            ScheduledManufacturingId(dependency.manufacturingId),
            dependency.dependsOn.map(ScheduledManufacturingId(_)).toSet,
          )
        }
        if graph.hasCycle then "dependencies: le dipendenze non devono formare un ciclo.".invalidNec
        else OrderService.Command.ChangeManufacturingDependencies(graph).validNec

  given orderDependenciesUpdateRequestCompanionOps: AnyRef with
    extension (companion: WorkDtos.OrderDependenciesUpdateRequest.type)
      def example: OrderDependenciesUpdateRequest = OrderDependenciesUpdateRequest(List(ManufacturingDependencyDto.example))

  /** Replaces the task dependency graph of a manufacturing. */
  given taskDependenciesUpdateRequestOps: AnyRef with
    extension (dto: TaskDependenciesUpdateRequest)
      def toCommand(manufacturingId: UUID): ValidatedNec[String, OrderService.Command] =
        import dto.*
        val graph = dependencies.foldLeft(ManufacturingDependencies()) { (current, dependency) =>
          current.addTaskDependencies(TaskId(dependency.taskId), dependency.dependsOn.map(TaskId(_)).toSet)
        }
        if graph.hasCycle then "dependencies: le dipendenze non devono formare un ciclo.".invalidNec
        else OrderService.Command.ChangeTaskDependencies(ScheduledManufacturingId(manufacturingId), graph).validNec

  given taskDependenciesUpdateRequestCompanionOps: AnyRef with
    extension (companion: WorkDtos.TaskDependenciesUpdateRequest.type)
      def example: TaskDependenciesUpdateRequest = TaskDependenciesUpdateRequest(List(TaskDependencyDto.example))

  /** Adds a new scheduled task (referencing a catalog task) to a manufacturing, optionally with a preferred employee. */
  given addTaskRequestOps: AnyRef with
    extension (dto: AddTaskRequest)
      def toCommand(manufacturingId: UUID, taskInstanceId: UUID): ValidatedNec[String, OrderService.Command] =
        import dto.*
        ScheduledTask.createScheduledTask(ScheduledTaskId(taskInstanceId), TaskId(taskId), expectedMinutes).map { task =>
          OrderService.Command.AddManufacturingTask(
            ScheduledManufacturingId(manufacturingId),
            task,
            dependsOn.map(TaskId(_)),
            preferredEmployeeId.map(EmployeeId(_)),
          )
        }

  given addTaskRequestCompanionOps: AnyRef with
    extension (companion: WorkDtos.AddTaskRequest.type)
      def example: AddTaskRequest =
        AddTaskRequest(UUID.fromString("00000000-0000-0000-0000-000000000301").nn, 480, Nil)

  given transitionRequestOps: AnyRef with
    extension (dto: TransitionRequest)
      def toCommand: ValidatedNec[String, OrderService.Command] =
        import dto.*
        normalizeKind(action) match
          case "suspend" => reason.traverse(_.refineValidatedNec[SuspensionReason]).map(OrderService.Command.Suspend.apply)
          case "reactivate" => OrderService.Command.Reactivate.validNec
          case "complete" => OrderService.Command.Complete.validNec
          case "deliver" => OrderService.Command.Deliver.validNec
          case "reopen" => OrderService.Command.Reopen.validNec
          case other => s"action '$other' non è un valore ammesso: usa suspend, reactivate, complete, deliver oppure reopen.".invalidNec

  given transitionRequestCompanionOps: AnyRef with
    extension (companion: WorkDtos.TransitionRequest.type) def example: TransitionRequest = TransitionRequest("suspend", Some("Waiting for material"))

  /** Recalibration of a single scheduled task instance: its completed minutes (progress) and/or its total expected minutes. */
  given taskProgressUpdateRequestOps: AnyRef with
    extension (dto: TaskProgressUpdateRequest)
      def toCommands(manufacturingId: UUID, taskId: UUID): ValidatedNec[String, List[OrderService.Command]] =
        import dto.*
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

  given taskProgressUpdateRequestCompanionOps: AnyRef with
    extension (companion: WorkDtos.TaskProgressUpdateRequest.type)
      def example: TaskProgressUpdateRequest = TaskProgressUpdateRequest(Some(360), Some(720))

  given setPreferredEmployeeRequestOps: AnyRef with
    extension (dto: SetPreferredEmployeeRequest)
      def toCommand(manufacturingId: UUID): OrderService.Command =
        import dto.*
        OrderService.Command.SetPreferredEmployee(ScheduledManufacturingId(manufacturingId), employeeId.map(EmployeeId(_)))

      def toTaskCommand(manufacturingId: UUID, taskId: UUID): OrderService.Command =
        import dto.*
        OrderService.Command.SetTaskPreferredEmployee(
          ScheduledManufacturingId(manufacturingId),
          ScheduledTaskId(taskId),
          employeeId.map(EmployeeId(_)),
        )

  given setPreferredEmployeeRequestCompanionOps: AnyRef with
    extension (companion: WorkDtos.SetPreferredEmployeeRequest.type) def example: SetPreferredEmployeeRequest = SetPreferredEmployeeRequest(None)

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

  given Schema[OrderUpdateRequest] = Schema.derived
  given Schema[ManufacturingUpdateRequest] = Schema.derived
  given Schema[OrderDependenciesUpdateRequest] = Schema.derived
  given Schema[TaskDependenciesUpdateRequest] = Schema.derived
  given Schema[AddTaskRequest] = Schema.derived
  given Schema[TransitionRequest] = Schema.derived
  given Schema[TaskProgressUpdateRequest] = Schema.derived
  given Schema[SetPreferredEmployeeRequest] = Schema.derived
end OrderCommandDtos
