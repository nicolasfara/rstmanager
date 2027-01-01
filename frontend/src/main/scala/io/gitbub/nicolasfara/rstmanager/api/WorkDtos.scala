package io.gitbub.nicolasfara.rstmanager.api

import java.util.UUID

import io.circe.Codec
import io.circe.derivation.ConfiguredCodec
import io.circe.generic.semiauto.deriveCodec
import io.gitbub.nicolasfara.rstmanager.api.Dtos.withDefaults

/** The API DTO mirrors of the task and manufacturing catalogs and the orders, re-exported by [[Dtos]]. */
object WorkDtos:
  // ---- Tasks (catalog) ---------------------------------------------------------------------------

  final case class TaskRequest(name: String, description: Option[String], requiredMinutes: Int, defaultEmployeeId: Option[UUID] = None)
  final case class TaskResponse(id: UUID, name: String, description: Option[String], requiredMinutes: Int, defaultEmployeeId: Option[UUID])

  // ---- Manufacturings (catalog) ------------------------------------------------------------------

  final case class ManufacturingCatalogDependencyDto(taskId: UUID, dependsOn: List[UUID])

  /** Default employee proposed for one task of the template when the manufacturing is scheduled inside an order. */
  final case class TaskDefaultEmployeeDto(taskId: UUID, employeeId: UUID)

  /** Per-task duration override (minutes) of the template; a task without an entry falls back to the task-catalog duration. */
  final case class TaskDurationOverrideDto(taskId: UUID, minutes: Int)

  /** A warehouse material consumed by **one** unit of the template: `quantity` is a decimal string (at most 3 decimals) in the material's unit. */
  final case class CatalogMaterialDto(materialId: UUID, quantity: String)

  /**
   * A per-unit material of the template as read back, with the material master data as the warehouse knows it now (absent for a material it no longer
   * knows; `unit` is the wire name).
   */
  final case class CatalogMaterialResponse(
      materialId: UUID,
      internalCode: Option[String],
      description: Option[String],
      unit: Option[String],
      archived: Boolean,
      quantity: String,
  )

  final case class ManufacturingCatalogRequest(
      code: String,
      name: String,
      description: Option[String],
      taskIds: List[UUID],
      dependencies: List[ManufacturingCatalogDependencyDto],
      defaultEmployees: Option[List[TaskDefaultEmployeeDto]] = None,
      taskDurations: Option[List[TaskDurationOverrideDto]] = None,
      materials: Option[List[CatalogMaterialDto]] = None,
  )

  final case class ManufacturingCatalogResponse(
      id: UUID,
      code: String,
      name: String,
      description: Option[String],
      taskIds: List[UUID],
      tasks: List[TaskResponse],
      dependencies: List[ManufacturingCatalogDependencyDto],
      totalRequiredMinutes: Int,
      defaultEmployees: List[TaskDefaultEmployeeDto] = Nil,
      taskDurations: List[TaskDurationOverrideDto] = Nil,
      materials: List[CatalogMaterialResponse] = Nil,
  )

  // ---- Orders ------------------------------------------------------------------------------------

  final case class TaskDependencyDto(taskId: UUID, dependsOn: List[UUID])

  /** Dependency edges of one manufacturing towards the manufacturings that must be completed before it. */
  final case class ManufacturingDependencyDto(manufacturingId: UUID, dependsOn: List[UUID])

  /** Dependency edges between the manufacturings of an order creation request, referenced by their position in `manufacturings`. */
  final case class ManufacturingDependencyByIndexDto(manufacturingIndex: Int, dependsOnIndexes: List[Int])

  final case class ScheduledTaskDto(
      id: UUID,
      taskId: UUID,
      status: String,
      expectedMinutes: Int,
      completedMinutes: Option[Int],
      completionDate: Option[String],
      preferredEmployeeId: Option[UUID] = None,
  )

  /**
   * A material line of a request: a warehouse material and the quantity used (canonical decimal string, at most 3 decimals). An absent `unitPrice` (4
   * decimals) keeps the price already frozen for the material in the manufacturing, or else lets the server freeze the material's current customer
   * price.
   */
  final case class MaterialLineDto(materialId: UUID, quantity: String, unitPrice: Option[String])

  /** `PUT /orders/{id}/manufacturings/{manufacturingId}/materials`: replaces the material lines of a manufacturing. */
  final case class MaterialsUpdateRequest(materials: List[MaterialLineDto])

  /**
   * A material line of a manufacturing as read back: the frozen `unitPrice` (4 decimals), the `lineCost` (2 decimals), and the material master data
   * as the warehouse knows it now (absent for a material it no longer knows; `unit` is the wire name).
   */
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

  /**
   * A manufacturing of an order creation / add-manufacturing request; `materials` may be omitted (no materials). `quantity` is the multiplier ×N (1
   * to 999, absent = 1): informative only, the task minutes and the material quantities must already be the totals for the N units (the server never
   * rescales them).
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
  )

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
      preferredEmployeeId: Option[UUID] = None,
      materials: List[MaterialLineResponse] = Nil,
      materialsCost: String = "0.00",
      quantity: Int = 1,
  )

  final case class SetPreferredEmployeeRequest(employeeId: Option[UUID])

  /** A new order; the server assigns its number. */
  final case class OrderRequest(
      customerId: UUID,
      creationDate: String,
      deliveryDate: String,
      promisedDeliveryDate: String,
      priority: String,
      manufacturings: List[ManufacturingDto],
      description: Option[String] = None,
      dependencies: Option[List[ManufacturingDependencyByIndexDto]] = None,
  )

  /** Partial update of an order: only the defined fields change. `deliveryDate` (customer delivery) is the same ISO text as [[OrderRequest]]. */
  final case class OrderUpdateRequest(
      priority: Option[String],
      promisedDeliveryDate: Option[String],
      description: Option[String] = None,
      deliveryDate: Option[String] = None,
  )
  final case class TransitionRequest(action: String, reason: Option[String])
  final case class TaskProgressUpdateRequest(completedMinutes: Option[Int], expectedMinutes: Option[Int])

  /** Replaces the dependency graph between the order manufacturings. */
  final case class OrderDependenciesUpdateRequest(dependencies: List[ManufacturingDependencyDto])

  /** Replaces the task dependency graph of a manufacturing. */
  final case class TaskDependenciesUpdateRequest(dependencies: List[TaskDependencyDto])

  /**
   * Update a manufacturing's free-text description, work deadline and/or lifecycle status (`reason` used when pausing). `quantity` (the multiplier
   * ×N, 1..999) is applied first by the server, which rescales the expected task durations and the material quantities proportionally.
   */
  final case class ManufacturingUpdateRequest(
      description: Option[String],
      completionDate: Option[String],
      status: Option[String],
      reason: Option[String],
      quantity: Option[Int] = None,
  )

  /** Add a new scheduled task (referencing a catalog task) to a manufacturing, optionally with a preferred employee. */
  final case class AddTaskRequest(taskId: UUID, expectedMinutes: Int, dependsOn: List[UUID], preferredEmployeeId: Option[UUID] = None)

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
      materialsCost: String = "0.00",
  )

  /** The number the next order would get: a preview, the server assigns the real one on creation. */
  final case class NextOrderNumberResponse(number: String)

  given Codec[TaskRequest] = deriveCodec
  given Codec[TaskResponse] = deriveCodec
  given Codec[ManufacturingCatalogDependencyDto] = deriveCodec
  given Codec[TaskDefaultEmployeeDto] = deriveCodec
  given Codec[TaskDurationOverrideDto] = deriveCodec
  given Codec[CatalogMaterialDto] = deriveCodec
  given Codec[CatalogMaterialResponse] = deriveCodec
  given Codec[ManufacturingCatalogRequest] = deriveCodec
  given Codec[ManufacturingCatalogResponse] = ConfiguredCodec.derived(using withDefaults)
  given Codec[TaskDependencyDto] = deriveCodec
  given Codec[ManufacturingDependencyDto] = deriveCodec
  given Codec[ManufacturingDependencyByIndexDto] = deriveCodec
  given Codec[ScheduledTaskDto] = deriveCodec
  given Codec[MaterialLineDto] = deriveCodec
  given Codec[MaterialsUpdateRequest] = deriveCodec
  given Codec[MaterialLineResponse] = deriveCodec
  given Codec[ManufacturingDto] = deriveCodec
  given Codec[ManufacturingResponse] = ConfiguredCodec.derived(using withDefaults)
  given Codec[SetPreferredEmployeeRequest] = deriveCodec
  given Codec[OrderRequest] = deriveCodec
  given Codec[OrderUpdateRequest] = deriveCodec
  given Codec[TransitionRequest] = deriveCodec
  given Codec[TaskProgressUpdateRequest] = deriveCodec
  given Codec[OrderDependenciesUpdateRequest] = deriveCodec
  given Codec[TaskDependenciesUpdateRequest] = deriveCodec
  given Codec[ManufacturingUpdateRequest] = deriveCodec
  given Codec[AddTaskRequest] = deriveCodec
  given Codec[OrderResponse] = ConfiguredCodec.derived(using withDefaults)
  given Codec[NextOrderNumberResponse] = deriveCodec
end WorkDtos
