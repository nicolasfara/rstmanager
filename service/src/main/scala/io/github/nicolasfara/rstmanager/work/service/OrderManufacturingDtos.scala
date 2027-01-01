package io.github.nicolasfara.rstmanager.work.service

import java.time.ZonedDateTime
import java.util.UUID

import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.service.http.RequestParsing.{
  formatDateTime as formatDate,
  normalizeKind,
  parseDateTime as parseDate,
  required,
}
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.warehouse.service.MaterialApp.StoredMaterial
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.{ ManufacturingCode, ManufacturingDependencies }
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingDependencies.*
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.*
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTask, ScheduledTaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTask.*

import cats.data.{ NonEmptyList, ValidatedNec }
import cats.syntax.all.*
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec
import io.github.iltotore.iron.*
import io.github.iltotore.iron.cats.*
import sttp.tapir.Schema

/** The manufacturings of the order API, with their scheduled tasks and task dependencies: the request shape and the response one. */
object OrderManufacturingDtos:
  import OrderMaterialDtos.{ MaterialCatalog, MaterialLineDto, MaterialLineResponse, given }

  final case class TaskDependencyDto(taskId: UUID, dependsOn: List[UUID])

  object TaskDependencyDto:
    val example: TaskDependencyDto =
      TaskDependencyDto(
        UUID.fromString("00000000-0000-0000-0000-000000000302").nn,
        List(UUID.fromString("00000000-0000-0000-0000-000000000301").nn),
      )

  /** Dependency edges of one manufacturing towards the manufacturings that must be completed before it. */
  final case class ManufacturingDependencyDto(manufacturingId: UUID, dependsOn: List[UUID])

  object ManufacturingDependencyDto:
    val example: ManufacturingDependencyDto =
      ManufacturingDependencyDto(
        UUID.fromString("00000000-0000-0000-0000-000000000602").nn,
        List(UUID.fromString("00000000-0000-0000-0000-000000000601").nn),
      )

  final case class ScheduledTaskDto(
      id: UUID,
      taskId: UUID,
      status: String,
      expectedMinutes: Int,
      completedMinutes: Option[Int],
      completionDate: Option[String],
      preferredEmployeeId: Option[UUID] = None,
  ):
    def toDomain(path: String): ValidatedNec[String, ScheduledTask] =
      TaskDuration.validatedNec(expectedMinutes).andThen { expected =>
        normalizeKind(status) match
          case "pending" => ScheduledTask.PendingTask(ScheduledTaskId(id), TaskId(taskId), expected).validNec
          case "in_progress" | "inprogress" =>
            required(completedMinutes, s"$path.completedMinutes").andThen(TaskDuration.validatedNec).map { completed =>
              ScheduledTask.InProgressTask(ScheduledTaskId(id), TaskId(taskId), expected, completed)
            }
          case "completed" =>
            (
              required(completedMinutes, s"$path.completedMinutes").andThen(TaskDuration.validatedNec),
              required(completionDate, s"$path.completionDate").andThen(parseDate(_, s"$path.completionDate")),
            ).mapN { (completed, completedOn) => ScheduledTask.CompletedTask(ScheduledTaskId(id), TaskId(taskId), expected, completed, completedOn) }
          case other => s"$path.status '$other' non è un valore ammesso: usa pending, in_progress oppure completed.".invalidNec
      }
  end ScheduledTaskDto

  object ScheduledTaskDto:
    val example: ScheduledTaskDto =
      ScheduledTaskDto(
        UUID.fromString("00000000-0000-0000-0000-000000000401").nn,
        UUID.fromString("00000000-0000-0000-0000-000000000301").nn,
        "pending",
        480,
        Some(0),
        None,
      )

    def fromDomain(task: ScheduledTask, preferredEmployeeId: Option[EmployeeId]): ScheduledTaskDto =
      val employee = preferredEmployeeId.map(_.value)
      task match
        case PendingTask(id, taskId, expected) => ScheduledTaskDto(id.value, taskId.value, "pending", expected.value, Some(0), None, employee)
        case InProgressTask(id, taskId, expected, completed) =>
          ScheduledTaskDto(id.value, taskId.value, "in_progress", expected.value, Some(completed.value), None, employee)
        case CompletedTask(id, taskId, expected, completed, completionDate) =>
          ScheduledTaskDto(id.value, taskId.value, "completed", expected.value, Some(completed.value), Some(formatDate(completionDate)), employee)

  /**
   * A manufacturing of an order creation request, or one added to an existing order. `quantity` is the multiplier ×N (1 to 999, default 1): it is
   * informative only, the task minutes and the material quantities must already be the totals for the N units (the service never scales them).
   */
  final case class ManufacturingDto(
      code: String,
      completionDate: String,
      status: String,
      tasks: List[ScheduledTaskDto],
      dependencies: List[TaskDependencyDto],
      startedAt: Option[String],
      completedAt: Option[String],
      pausedAt: Option[String],
      pauseReason: Option[String],
      description: Option[String] = None,
      preferredEmployeeId: Option[UUID] = None,
      materials: Option[List[MaterialLineDto]] = None,
      quantity: Option[Int] = None,
  ):
    /** The warehouse materials named by the material lines. */
    def materialIds: List[MaterialId] = materials.getOrElse(Nil).map(line => MaterialId(line.materialId)).distinct

    def toDomain(path: String, id: UUID, catalog: MaterialCatalog): ValidatedNec[String, ScheduledManufacturing] =
      val taskList = tasks.zipWithIndex.traverse { case (task, index) => task.toDomain(s"$path.tasks[$index]") }
        .andThen(list => NonEmptyList.fromList(list).toValidNec(s"$path.tasks: la lavorazione deve avere almeno una task"))

      val dependencyGraph = dependencies.foldLeft(ManufacturingDependencies()) { (current, dependency) =>
        current.addTaskDependencies(TaskId(dependency.taskId), dependency.dependsOn.map(TaskId(_)).toSet)
      }

      val validatedDependencies = taskList.andThen { scheduledTasks =>
        val knownIds = scheduledTasks.toList.map(_.taskId).toSet
        val referencedIds = dependencyGraph.toEdgePairs.flatMap((source, target) => List(source, target)).toSet
        val unknownIds = referencedIds.filterNot(knownIds.contains)
        if unknownIds.nonEmpty then
          s"$path.dependencies: alcune dipendenze indicano task che non fanno parte della lavorazione: ${unknownIds.toList.map(_.toString).sorted.mkString(", ")}".invalidNec
        else if dependencyGraph.hasCycle then s"$path.dependencies: le dipendenze non devono formare un ciclo.".invalidNec
        else dependencyGraph.validNec
      }

      val taskPreferredEmployees = tasks.flatMap(task => task.preferredEmployeeId.map(ScheduledTaskId(task.id) -> EmployeeId(_))).toMap
      val materialLines = catalog.resolve(s"$path.materials", materials.getOrElse(Nil), Nil)
      val multiplier = quantity.getOrElse(1).refineValidatedNec[ManufacturingQuantity].leftMap(_.map(message => s"$path.quantity: $message"))
      val info = (
        manufacturingCode(code),
        parseDate(completionDate, s"$path.completionDate"),
        taskList,
        validatedDependencies,
        materialLines,
        multiplier,
      ).mapN { (code, expectedCompletionDate, scheduledTasks, taskDependencies, scheduledMaterials, times) =>
        ScheduledManufacturingInfo(
          ScheduledManufacturingId(id),
          code,
          expectedCompletionDate,
          scheduledTasks,
          taskDependencies,
          description.map(_.trim.nn).filter(_.nonEmpty),
          preferredEmployeeId.map(EmployeeId(_)),
          taskPreferredEmployees,
          scheduledMaterials,
          times,
        )
      }

      info.andThen { manufacturingInfo =>
        normalizeKind(status) match
          case "not_started" | "notstarted" => ScheduledManufacturing.NotStartedManufacturing(manufacturingInfo).validNec
          case "in_progress" | "inprogress" =>
            required(startedAt, s"$path.startedAt").andThen(parseDate(_, s"$path.startedAt")).map { started =>
              ScheduledManufacturing.InProgressManufacturing(manufacturingInfo, started)
            }
          case "paused" =>
            (
              required(startedAt, s"$path.startedAt").andThen(parseDate(_, s"$path.startedAt")),
              required(pausedAt, s"$path.pausedAt").andThen(parseDate(_, s"$path.pausedAt")),
            ).mapN { (started, paused) => ScheduledManufacturing.PausedManufacturing(manufacturingInfo, pauseReason, started, paused) }
          case "completed" =>
            (
              required(startedAt, s"$path.startedAt").andThen(parseDate(_, s"$path.startedAt")),
              required(completedAt, s"$path.completedAt").andThen(parseDate(_, s"$path.completedAt")),
            ).mapN { (started, completed) => ScheduledManufacturing.CompletedManufacturing(manufacturingInfo, started, completed) }
          case other => s"$path.status '$other' non è un valore ammesso: usa not_started, in_progress, paused oppure completed.".invalidNec
      }
    end toDomain
  end ManufacturingDto

  object ManufacturingDto:
    val example: ManufacturingDto =
      ManufacturingDto(
        "MFG-2026-001",
        "2026-06-19T17:00:00.000Z",
        "not_started",
        List(
          ScheduledTaskDto.example,
          ScheduledTaskDto(
            UUID.fromString("00000000-0000-0000-0000-000000000402").nn,
            UUID.fromString("00000000-0000-0000-0000-000000000302").nn,
            "pending",
            12,
            Some(0),
            None,
          ),
        ),
        List(TaskDependencyDto.example),
        None,
        None,
        None,
        None,
        Some("Serramenti in alluminio per la commessa"),
        None,
        Some(List(MaterialLineDto.example)),
        Some(1),
      )

    def fromDomain(manufacturing: ScheduledManufacturing, materials: Map[MaterialId, StoredMaterial]): ManufacturingResponse =
      val info = manufacturing.info
      val (status, startedAt, endedAt, reason) = manufacturing match
        case ScheduledManufacturing.NotStartedManufacturing(_) => ("not_started", None, None, None)
        case ScheduledManufacturing.InProgressManufacturing(_, started) => ("in_progress", Some(started), None, None)
        case ScheduledManufacturing.PausedManufacturing(_, pauseReason, started, paused) => ("paused", Some(started), Some(paused), pauseReason)
        case ScheduledManufacturing.CompletedManufacturing(_, started, completed) => ("completed", Some(started), Some(completed), None)
      ManufacturingResponse(
        info.id.value,
        info.code,
        formatDate(info.completionDate),
        status,
        startedAt.map(formatDate),
        endedAt.map(formatDate),
        reason,
        info.tasks.toList.map(task => ScheduledTaskDto.fromDomain(task, info.taskPreferredEmployees.get(task.id))),
        info.dependencies.toEdgePairs.groupMap(_._1)(_._2).toList.map((taskId, dependsOn) => TaskDependencyDto(taskId.value, dependsOn.map(_.value))),
        info.description,
        info.preferredEmployeeId.map(_.value),
        info.materials.map(MaterialLineResponse.fromDomain(_, materials)),
        info.materialsCost.toDecimalString,
        info.quantity,
      )
    end fromDomain
  end ManufacturingDto

  final case class ManufacturingResponse(
      id: UUID,
      code: String,
      completionDate: String,
      status: String,
      startedAt: Option[String],
      endedAt: Option[String],
      pauseReason: Option[String],
      tasks: List[ScheduledTaskDto],
      dependencies: List[TaskDependencyDto],
      description: Option[String],
      preferredEmployeeId: Option[UUID],
      materials: List[MaterialLineResponse],
      materialsCost: String,
      quantity: Int,
  )

  private def manufacturingCode(value: String): ValidatedNec[String, String :| ManufacturingCode] =
    value.refineValidatedNec[ManufacturingCode]

  given Codec[TaskDependencyDto] = deriveCodec
  given Codec[ManufacturingDependencyDto] = deriveCodec
  given Codec[ScheduledTaskDto] = deriveCodec
  given Codec[ManufacturingDto] = deriveCodec
  given Codec[ManufacturingResponse] = deriveCodec

  given Schema[TaskDependencyDto] = Schema.derived
  given Schema[ManufacturingDependencyDto] = Schema.derived
  given Schema[ScheduledTaskDto] = Schema.derived
  given Schema[ManufacturingDto] = Schema.derived
  given Schema[ManufacturingResponse] = Schema.derived
end OrderManufacturingDtos
