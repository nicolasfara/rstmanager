package io.github.nicolasfara.rstmanager.work.service

import java.util.{ Locale, UUID }

import io.github.nicolasfara.rstmanager.customer.domain.CustomerId
import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.warehouse.domain.{ Quantity, UnitPrice }
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.warehouse.service.MaterialApp.StoredMaterial
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.{ ManufacturingCode, ManufacturingDependencies }
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingDependencies.*
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.*
import io.github.nicolasfara.rstmanager.work.domain.order.*
import io.github.nicolasfara.rstmanager.work.domain.order.OrderDependencies.*
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTask, ScheduledTaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTask.*

import cats.data.{ NonEmptyList, ValidatedNec }
import cats.syntax.all.*
import com.github.nscala_time.time.Imports.DateTime
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec
import io.github.iltotore.iron.*
import io.github.iltotore.iron.cats.*
import sttp.tapir.Schema

/** JSON DTOs and conversions for the order REST API (request graph adapted from the planning input DTOs). */
object OrderDtos:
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

  /** Dependency edges between the manufacturings of an order creation request, referenced by their position in `manufacturings`. */
  final case class ManufacturingDependencyByIndexDto(manufacturingIndex: Int, dependsOnIndexes: List[Int])

  object ManufacturingDependencyByIndexDto:
    val example: ManufacturingDependencyByIndexDto = ManufacturingDependencyByIndexDto(1, List(0))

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
          case other => s"$path.status '$other' is not supported. Use pending, in_progress, or completed.".invalidNec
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
   * A material line of a request: a warehouse material and the quantity used (decimal string, at most 3 decimals). A missing `unitPrice` keeps the
   * price already frozen for the material in the manufacturing, or else freezes the material's current customer price.
   */
  final case class MaterialLineDto(materialId: UUID, quantity: String, unitPrice: Option[String])

  object MaterialLineDto:
    val example: MaterialLineDto = MaterialLineDto(UUID.fromString("00000000-0000-0000-0000-000000000c01").nn, "2.500", None)

  /** Replaces the materials of a manufacturing. */
  final case class MaterialsUpdateRequest(materials: List[MaterialLineDto]):
    def materialIds: List[MaterialId] = materials.map(line => MaterialId(line.materialId)).distinct

    def toCommand(manufacturingId: UUID, catalog: MaterialCatalog, current: List[ScheduledMaterial]): ValidatedNec[String, OrderService.Command] =
      catalog
        .resolve("materials", materials, current)
        .map(OrderService.Command.SetManufacturingMaterials(ScheduledManufacturingId(manufacturingId), _))

  object MaterialsUpdateRequest:
    val example: MaterialsUpdateRequest =
      MaterialsUpdateRequest(
        List(MaterialLineDto.example, MaterialLineDto(UUID.fromString("00000000-0000-0000-0000-000000000c02").nn, "4", Some("12.5000"))),
      )

  /**
   * The warehouse materials named by the material lines of a request, as loaded by the service (active and archived ones).
   *
   * Turns the lines into [[ScheduledMaterial]]s, reporting every problem in Italian: an unknown material, an archived material added anew (a line
   * already in the manufacturing may keep it), a zero or malformed quantity, decimals for a material counted in pieces, a malformed price, a material
   * in more than one line.
   */
  final case class MaterialCatalog(materials: Map[MaterialId, StoredMaterial]):
    /** The lines at `path` (`materials`, `manufacturings[0].materials`, …), against the manufacturing's `current` materials. */
    def resolve(path: String, lines: List[MaterialLineDto], current: List[ScheduledMaterial]): ValidatedNec[String, List[ScheduledMaterial]] =
      val currentByMaterial = current.map(material => material.materialId -> material).toMap
      val resolved =
        lines.zipWithIndex.traverse((line, index) => resolveLine(s"$path[$index]", line, currentByMaterial.get(MaterialId(line.materialId))))
      resolved <* distinct(path, lines.map(_.materialId))

    /**
     * The per-unit material lines of a catalog manufacturing at `path`, as `(material, quantity)` pairs: the same checks as [[resolve]] without the
     * price. A material in `kept` (already in the template) may stay archived or unknown; a new line must name an active material.
     */
    def resolveQuantities(path: String, lines: List[(UUID, String)], kept: Set[MaterialId]): ValidatedNec[String, List[(MaterialId, Quantity)]] =
      val resolved = lines.zipWithIndex.traverse { case ((rawId, rawQuantity), index) =>
        val linePath = s"$path[$index]"
        val materialId = MaterialId(rawId)
        (material(linePath, materialId, kept.contains(materialId)), quantity(linePath, rawQuantity)).tupled.andThen { (stored, used) =>
          counted(linePath, materialId, stored, used).as(materialId -> used)
        }
      }
      resolved <* distinct(path, lines.map(_._1))

    private def resolveLine(path: String, line: MaterialLineDto, kept: Option[ScheduledMaterial]): ValidatedNec[String, ScheduledMaterial] =
      val materialId = MaterialId(line.materialId)
      (material(path, materialId, kept.isDefined), quantity(path, line.quantity), price(path, line.unitPrice)).tupled.andThen {
        (stored, used, explicitPrice) =>
          val unitPrice = explicitPrice.orElse(kept.map(_.unitPrice)).orElse(stored.map(_.info.customerPrice))
          counted(path, materialId, stored, used).andThen { _ =>
            unitPrice
              .toValidNec(s"$path.unitPrice: indica il prezzo unitario del materiale ${label(materialId)}")
              .map(ScheduledMaterial(materialId, used, _))
          }
      }

    /** Each material in one line only. */
    private def distinct(path: String, ids: List[UUID]): ValidatedNec[String, Unit] =
      ids.groupBy(identity).collect { case (id, occurrences) if occurrences.size > 1 => id }.toList.sortBy(_.toString).traverse_ { id =>
        s"$path: il materiale ${label(MaterialId(id))} compare in più righe; indica la quantità totale in una sola riga".invalidNec[Unit]
      }

    /** The materials of the catalog counted in whole units (pieces, packs): a rescaled quantity of theirs is rounded up to a whole unit. */
    def wholeUnitMaterials: Set[MaterialId] = materials.collect { case (id, stored) if !stored.info.unit.allowsFractions => id }.toSet

    /** A material counted in whole units (pieces, packs) takes a whole quantity. */
    private def counted(path: String, materialId: MaterialId, stored: Option[StoredMaterial], used: Quantity): ValidatedNec[String, Unit] =
      if stored.forall(_.info.unit.allowsFractions) || used.isWhole then ().validNec
      else
        s"$path.quantity: il materiale ${label(materialId)} è gestito a unità intere (pezzi/confezioni), la quantità deve essere un numero intero".invalidNec

    /** The material of a line: it must exist and be active, unless the line is `kept` from the current materials (which keeps archived materials). */
    private def material(path: String, materialId: MaterialId, kept: Boolean): ValidatedNec[String, Option[StoredMaterial]] =
      materials.get(materialId) match
        case Some(stored) if stored.archived && !kept =>
          s"$path.materialId: il materiale ${label(materialId)} è archiviato e non può essere aggiunto alla lavorazione".invalidNec
        case Some(stored) => Some(stored).validNec
        case None if kept => None.validNec
        case None => s"$path.materialId: il materiale ${materialId.value} non esiste".invalidNec

    private def quantity(path: String, raw: String): ValidatedNec[String, Quantity] =
      Quantity
        .fromDecimalString(raw)
        .leftMap(message => s"$path.quantity: $message")
        .flatMap(value => Either.cond(value.value > 0L, value, s"$path.quantity: la quantità deve essere maggiore di zero"))
        .toValidatedNec

    private def price(path: String, raw: Option[String]): ValidatedNec[String, Option[UnitPrice]] =
      raw.map(_.trim.nn).filter(_.nonEmpty).traverse(UnitPrice.fromDecimalString(_).leftMap(message => s"$path.unitPrice: $message").toValidatedNec)

    private def label(materialId: MaterialId): String = materials.get(materialId).fold(materialId.value.toString)(_.info.internalCode)
  end MaterialCatalog

  object MaterialCatalog:
    /** No material: only requests without materials pass. */
    val empty: MaterialCatalog = MaterialCatalog(Map.empty)

  /** A material line of a manufacturing, with the material master data as the warehouse knows it now (none when it is not known). */
  final case class MaterialLineResponse(
      materialId: UUID,
      internalCode: Option[String],
      description: Option[String],
      unit: Option[String],
      archived: Boolean,
      quantity: String,
      unitPrice: String,
      lineCost: String,
  )

  object MaterialLineResponse:
    def fromDomain(material: ScheduledMaterial, materials: Map[MaterialId, StoredMaterial]): MaterialLineResponse =
      val stored = materials.get(material.materialId)
      MaterialLineResponse(
        material.materialId.value,
        stored.map(_.info.internalCode),
        stored.map(_.info.description),
        stored.map(_.info.unit.wireName),
        stored.exists(_.archived),
        material.quantity.toDecimalString,
        material.unitPrice.toDecimalString,
        material.lineCost.toDecimalString,
      )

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
        .andThen(list => NonEmptyList.fromList(list).toValidNec(s"$path.tasks must contain at least one task"))

      val dependencyGraph = dependencies.foldLeft(ManufacturingDependencies()) { (current, dependency) =>
        current.addTaskDependencies(TaskId(dependency.taskId), dependency.dependsOn.map(TaskId(_)).toSet)
      }

      val validatedDependencies = taskList.andThen { scheduledTasks =>
        val knownIds = scheduledTasks.toList.map(_.taskId).toSet
        val referencedIds = dependencyGraph.toEdgePairs.flatMap((source, target) => List(source, target)).toSet
        val unknownIds = referencedIds.filterNot(knownIds.contains)
        if unknownIds.nonEmpty then
          s"$path.dependencies references tasks not part of this manufacturing: ${unknownIds.toList.map(_.toString).sorted.mkString(", ")}".invalidNec
        else if dependencyGraph.hasCycle then s"$path.dependencies must not contain cycles.".invalidNec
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
          case other => s"$path.status '$other' is not supported. Use not_started, in_progress, paused, or completed.".invalidNec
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

  /** A new order; its number is not part of the request: the server assigns it ([[OrderNumbers]]). */
  final case class OrderRequest(
      customerId: UUID,
      creationDate: String,
      deliveryDate: String,
      promisedDeliveryDate: String,
      priority: String,
      manufacturings: List[ManufacturingDto],
      description: Option[String] = None,
      dependencies: Option[List[ManufacturingDependencyByIndexDto]] = None,
  ):
    /** The warehouse materials named by the material lines of every manufacturing. */
    def materialIds: List[MaterialId] = manufacturings.flatMap(_.materialIds).distinct

    def toDomain(id: UUID, number: String :| OrderNumber, catalog: MaterialCatalog): ValidatedNec[String, (OrderData, DateTime)] =
      toDomain(id, number, () => UUID.randomUUID().nn, catalog)

    def toDomain(
        id: UUID,
        number: String :| OrderNumber,
        nextManufacturingId: () => UUID,
        catalog: MaterialCatalog,
    ): ValidatedNec[String, (OrderData, DateTime)] =
      val manufacturingIds = manufacturings.map(_ => nextManufacturingId())
      val manufacturingList = manufacturings
        .zip(manufacturingIds)
        .zipWithIndex
        .traverse { case ((manufacturing, manufacturingId), index) =>
          manufacturing.toDomain(s"manufacturings[$index]", manufacturingId, catalog)
        }
        .andThen(list => NonEmptyList.fromList(list).toValidNec("manufacturings must contain at least one manufacturing"))

      (
        parseDate(creationDate, "creationDate"),
        parseDate(deliveryDate, "deliveryDate"),
        parseDate(promisedDeliveryDate, "promisedDeliveryDate"),
        priorityToDomain(priority, "priority"),
        manufacturingList,
        dependencyGraph(manufacturingIds),
      ).mapN { (createdAt, expectedDelivery, promisedDelivery, orderPriority, manufacturingNel, manufacturingDependencies) =>
        (
          OrderData(
            OrderId(id),
            number,
            CustomerId(customerId),
            createdAt,
            expectedDelivery,
            orderPriority,
            manufacturingNel,
            description.map(_.trim.nn).filter(_.nonEmpty),
            manufacturingDependencies,
          ),
          promisedDelivery,
        )
      }
    end toDomain

    /** Resolves the index-based dependency entries against the generated manufacturing ids and validates the resulting graph. */
    private def dependencyGraph(manufacturingIds: List[UUID]): ValidatedNec[String, OrderDependencies] =
      val count = manufacturingIds.size
      def validIndex(value: Int, path: String): ValidatedNec[String, Int] =
        if value >= 0 && value < count then value.validNec
        else s"$path must be a manufacturing index between 0 and ${count - 1}.".invalidNec

      dependencies
        .getOrElse(Nil)
        .zipWithIndex
        .traverse { case (dependency, index) =>
          val path = s"dependencies[$index]"
          (
            validIndex(dependency.manufacturingIndex, s"$path.manufacturingIndex"),
            dependency.dependsOnIndexes.zipWithIndex.traverse { case (dependsOnIndex, position) =>
              validIndex(dependsOnIndex, s"$path.dependsOnIndexes[$position]")
            },
          ).mapN { (sourceIndex, dependsOnIndexes) =>
            (manufacturingIds(sourceIndex), dependsOnIndexes.map(manufacturingIds(_)))
          }
        }
        .andThen { resolvedEdges =>
          val graph = resolvedEdges.foldLeft(OrderDependencies.empty) { case (current, (source, dependsOn)) =>
            current.addManufacturingDependencies(ScheduledManufacturingId(source), dependsOn.map(ScheduledManufacturingId(_)).toSet)
          }
          if graph.hasCycle then "dependencies must not contain cycles.".invalidNec
          else graph.validNec
        }
    end dependencyGraph
  end OrderRequest

  object OrderRequest:
    val example: OrderRequest =
      OrderRequest(
        UUID.fromString("00000000-0000-0000-0000-000000000201").nn,
        "2026-06-14T09:00:00.000Z",
        "2026-06-22T17:00:00.000Z",
        "2026-06-22T17:00:00.000Z",
        "urgent",
        List(ManufacturingDto.example),
      )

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
      if graph.hasCycle then "dependencies must not contain cycles.".invalidNec
      else OrderService.Command.ChangeManufacturingDependencies(graph).validNec

  object OrderDependenciesUpdateRequest:
    val example: OrderDependenciesUpdateRequest = OrderDependenciesUpdateRequest(List(ManufacturingDependencyDto.example))

  /** Replaces the task dependency graph of a manufacturing. */
  final case class TaskDependenciesUpdateRequest(dependencies: List[TaskDependencyDto]):
    def toCommand(manufacturingId: UUID): ValidatedNec[String, OrderService.Command] =
      val graph = dependencies.foldLeft(ManufacturingDependencies()) { (current, dependency) =>
        current.addTaskDependencies(TaskId(dependency.taskId), dependency.dependsOn.map(TaskId(_)).toSet)
      }
      if graph.hasCycle then "dependencies must not contain cycles.".invalidNec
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
        case other => s"action '$other' is not supported. Use suspend, reactivate, complete, deliver, or reopen.".invalidNec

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
      if minutes < 1 then "expectedMinutes must be at least 1.".invalidNec
      else TaskDuration.validatedNec(minutes).leftMap(_.map(m => s"expectedMinutes $m"))

  object TaskProgressUpdateRequest:
    val example: TaskProgressUpdateRequest = TaskProgressUpdateRequest(Some(360), Some(720))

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

  final case class SetPreferredEmployeeRequest(employeeId: Option[UUID]):
    def toCommand(manufacturingId: UUID): OrderService.Command =
      OrderService.Command.SetPreferredEmployee(ScheduledManufacturingId(manufacturingId), employeeId.map(EmployeeId(_)))

    def toTaskCommand(manufacturingId: UUID, taskId: UUID): OrderService.Command =
      OrderService.Command.SetTaskPreferredEmployee(ScheduledManufacturingId(manufacturingId), ScheduledTaskId(taskId), employeeId.map(EmployeeId(_)))

  object SetPreferredEmployeeRequest:
    val example: SetPreferredEmployeeRequest = SetPreferredEmployeeRequest(None)

  final case class OrderResponse(
      id: UUID,
      number: String,
      customerId: UUID,
      status: String,
      priority: String,
      creationDate: String,
      deliveryDate: String,
      promisedDeliveryDate: Option[String],
      manufacturings: List[ManufacturingResponse],
      description: Option[String],
      dependencies: List[ManufacturingDependencyDto],
      materialsCost: String,
  )

  object OrderResponse:
    /** The warehouse materials named by the material lines of `order`, whose master data the response shows. */
    def materialIds(order: Order): List[MaterialId] =
      order.orderData.toList.flatMap(_.setOfManufacturing.toList.flatMap(_.info.materials.map(_.materialId))).distinct

    def fromDomain(order: Order, materials: Map[MaterialId, StoredMaterial]): Option[OrderResponse] =
      dataAndStatus(order).map { case (data, status, promised) =>
        OrderResponse(
          data.id.value,
          data.number,
          data.customerId.value,
          status,
          data.priority.toString.toLowerCase(Locale.ROOT).nn,
          formatDate(data.creationDate),
          formatDate(data.deliveryDate),
          promised.map(formatDate),
          data.setOfManufacturing.toList.map(ManufacturingDto.fromDomain(_, materials)),
          data.description,
          data.dependencies.toEdgePairs
            .groupMap(_._1)(_._2)
            .toList
            .map((manufacturingId, dependsOn) => ManufacturingDependencyDto(manufacturingId.value, dependsOn.map(_.value))),
          data.materialsCost.toDecimalString,
        )
      }

    private def dataAndStatus(order: Order): Option[(OrderData, String, Option[DateTime])] = order match
      case Order.NewOrder => None
      case Order.InProgressOrder(data, promised) => Some((data, "in_progress", Some(promised)))
      case Order.SuspendedOrder(data, promised, _, _) => Some((data, "suspended", Some(promised)))
      case Order.CompletedOrder(data, _, _) => Some((data, "completed", None))
      case Order.DeliveredOrder(data, _, _) => Some((data, "delivered", None))
      case Order.CancelledOrder(data, _, _) => Some((data, "cancelled", None))
  end OrderResponse

  private def priorityToDomain(value: String, path: String): ValidatedNec[String, OrderPriority] =
    normalizeKind(value) match
      case "normal" => OrderPriority.Normal.validNec
      case "urgent" => OrderPriority.Urgent.validNec
      case other => s"$path '$other' is not supported. Use normal or urgent.".invalidNec

  private def manufacturingStatusToDomain(value: String): ValidatedNec[String, ManufacturingStatus] =
    normalizeKind(value) match
      case "not_started" | "notstarted" => ManufacturingStatus.NotStarted.validNec
      case "in_progress" | "inprogress" => ManufacturingStatus.InProgress.validNec
      case "paused" => ManufacturingStatus.Paused.validNec
      case "completed" => ManufacturingStatus.Completed.validNec
      case other => s"status '$other' is not supported. Use not_started, in_progress, paused, or completed.".invalidNec

  /** Trims free text and collapses blank strings to `None`, so an empty value clears the field. */
  private def normalizeText(value: String): Option[String] = Some(value.trim.nn).filter(_.nonEmpty)

  private def manufacturingCode(value: String): ValidatedNec[String, String :| ManufacturingCode] =
    value.refineValidatedNec[ManufacturingCode]

  private def parseDate(value: String, path: String): ValidatedNec[String, DateTime] =
    Either.catchNonFatal(DateTime.parse(value)).leftMap(_ => s"$path must be an ISO-8601 date-time.").toValidatedNec

  private def required[A](value: Option[A], path: String): ValidatedNec[String, A] = value.toValidNec(s"$path is required.")

  private def normalizeKind(value: String): String = value.trim.nn.toLowerCase(Locale.ROOT).nn.replace('-', '_').nn

  private def formatDate(value: DateTime): String = value.toString

  given Codec[TaskDependencyDto] = deriveCodec
  given Codec[ManufacturingDependencyDto] = deriveCodec
  given Codec[ManufacturingDependencyByIndexDto] = deriveCodec
  given Codec[ScheduledTaskDto] = deriveCodec
  given Codec[MaterialLineDto] = deriveCodec
  given Codec[MaterialsUpdateRequest] = deriveCodec
  given Codec[MaterialLineResponse] = deriveCodec
  given Codec[ManufacturingDto] = deriveCodec
  given Codec[OrderRequest] = deriveCodec
  given Codec[OrderUpdateRequest] = deriveCodec
  given Codec[ManufacturingUpdateRequest] = deriveCodec
  given Codec[OrderDependenciesUpdateRequest] = deriveCodec
  given Codec[TaskDependenciesUpdateRequest] = deriveCodec
  given Codec[AddTaskRequest] = deriveCodec
  given Codec[TransitionRequest] = deriveCodec
  given Codec[TaskProgressUpdateRequest] = deriveCodec
  given Codec[ManufacturingResponse] = deriveCodec
  given Codec[SetPreferredEmployeeRequest] = deriveCodec
  given Codec[OrderResponse] = deriveCodec

  /** The number the next order would get: a preview, the server assigns the real one on creation. */
  final case class NextOrderNumberResponse(number: String)
  given Codec[NextOrderNumberResponse] = deriveCodec

  given Schema[TaskDependencyDto] = Schema.derived
  given Schema[ManufacturingDependencyDto] = Schema.derived
  given Schema[ManufacturingDependencyByIndexDto] = Schema.derived
  given Schema[ScheduledTaskDto] = Schema.derived
  given Schema[MaterialLineDto] = Schema.derived
  given Schema[MaterialsUpdateRequest] = Schema.derived
  given Schema[MaterialLineResponse] = Schema.derived
  given Schema[ManufacturingDto] = Schema.derived
  given Schema[OrderRequest] = Schema.derived
  given Schema[OrderUpdateRequest] = Schema.derived
  given Schema[ManufacturingUpdateRequest] = Schema.derived
  given Schema[OrderDependenciesUpdateRequest] = Schema.derived
  given Schema[TaskDependenciesUpdateRequest] = Schema.derived
  given Schema[AddTaskRequest] = Schema.derived
  given Schema[TransitionRequest] = Schema.derived
  given Schema[TaskProgressUpdateRequest] = Schema.derived
  given Schema[ManufacturingResponse] = Schema.derived
  given Schema[SetPreferredEmployeeRequest] = Schema.derived
  given Schema[OrderResponse] = Schema.derived
  given Schema[NextOrderNumberResponse] = Schema.derived
end OrderDtos
