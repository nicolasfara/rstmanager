package io.github.nicolasfara.rstmanager.work.service

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.CustomerDtos.CustomerResponse
import io.github.nicolasfara.rstmanager.api.list.{ OrderList, Page }
import io.github.nicolasfara.rstmanager.customer.domain.Customer
import io.github.nicolasfara.rstmanager.customer.service.CustomerApp
import io.github.nicolasfara.rstmanager.customer.service.CustomerHttpApi.given
import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.hr.service.EmployeeApp
import io.github.nicolasfara.rstmanager.planning.service.PlanningClock
import io.github.nicolasfara.rstmanager.service.auth.Role
import io.github.nicolasfara.rstmanager.service.http.{ ApiError, ApiSecurity, ListParams, Secured }
import io.github.nicolasfara.rstmanager.service.http.ListParams.given
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.warehouse.service.{ MaterialApp, WarehouseHttpSupport }
import io.github.nicolasfara.rstmanager.warehouse.service.MaterialApp.StoredMaterial
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.{ ScheduledManufacturingError, ScheduledManufacturingId }
import io.github.nicolasfara.rstmanager.work.domain.order.{ CancellationReason, Order, OrderData, OrderError, OrderId, OrderService }
import io.github.nicolasfara.rstmanager.work.domain.task.TaskId
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTaskId

import cats.data.{ Validated, ValidatedNec }
import cats.effect.IO
import cats.syntax.all.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.cats.*
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.json.circe.*
import sttp.tapir.server.ServerEndpoint

/** JSON DTOs, tapir endpoints, and http4s server logic for the order CRUD API, wired to the event-sourced order aggregate. */
object OrderHttpApi:
  import ApiError.ApiFailure
  import OrderDtos.*
  import OrderDtos.given

  private[service] def conflict(error: OrderError): ApiFailure = error match
    case OrderError.DuplicateMaterials(_, materialIds) =>
      ApiError.conflict("duplicate-materials", "Un materiale compare in più righe della lavorazione.", materialList(materialIds))
    case OrderError.NonPositiveMaterialQuantity(_, materialIds) =>
      ApiError.conflict("non-positive-material-quantity", "La quantità di ogni materiale deve essere maggiore di zero.", materialList(materialIds))
    case OrderError.ManufacturingAlreadyCompleted(manufacturingId) =>
      ApiError.conflict("manufacturing-already-completed", "La lavorazione è già completata.", List(manufacturingId.value.toString))
    case OrderError.TaskAlreadyCompleted(_, taskId) =>
      ApiError.conflict("task-already-completed", "La task è già completata.", List(taskId.value.toString))
    case OrderError.ManufacturingError(ScheduledManufacturingError.CompletedManufacturingQuantityLocked) =>
      ApiError.conflict("manufacturing-quantity-locked", "Lavorazione completata: la quantità non è modificabile.", Nil)
    case OrderError.ManufacturingError(ScheduledManufacturingError.RescaleOutOfRange) =>
      ApiError.conflict(
        "manufacturing-rescale-out-of-range",
        "Con la nuova quantità la durata di una task o la quantità di un materiale supererebbe il massimo consentito.",
        Nil,
      )
    case other => ApiError.conflict("order-command-rejected", "Il comando sull'ordine è stato rifiutato.", List(other.toString))

  /** Like [[conflict]], saying in Italian why the materials of the manufacturing cannot change. */
  private def materialsConflict(error: OrderError): ApiFailure = error match
    case OrderError.OrderMustBeInProgressOrPaused =>
      ApiError.conflict(
        "order-not-editable",
        "I materiali si possono modificare solo per un ordine in corso o sospeso: riapri l'ordine per modificarli.",
        Nil,
      )
    case OrderError.ManufacturingNotFound(manufacturingId) => manufacturingNotFound(manufacturingId.value)
    case other => conflict(other)

  /** Like [[conflict]], saying in Italian why the manufacturing cannot be completed. */
  private def completeManufacturingConflict(error: OrderError): ApiFailure = error match
    case OrderError.OrderMustBeInProgressOrPaused =>
      ApiError.conflict(
        "order-not-editable",
        "Si può completare una lavorazione solo in un ordine in corso o sospeso: riapri l'ordine per modificarla.",
        Nil,
      )
    case OrderError.ManufacturingNotFound(manufacturingId) => manufacturingNotFound(manufacturingId.value)
    case other => conflict(other)

  /** Like [[conflict]], saying in Italian why the task cannot be completed; an unknown manufacturing or task is answered with 404. */
  private[service] def completeTaskConflict(error: OrderError): ApiFailure = error match
    case OrderError.OrderMustBeInProgressOrPaused =>
      ApiError.conflict(
        "order-not-editable",
        "Si può completare una task solo in un ordine in corso o sospeso: riapri l'ordine per modificarla.",
        Nil,
      )
    case OrderError.ManufacturingNotFound(manufacturingId) => manufacturingNotFound(manufacturingId.value)
    case OrderError.ManufacturingError(ScheduledManufacturingError.TaskIdNotFound(taskId)) =>
      StatusCode.NotFound -> ApiError("not-found", "La task richiesta non esiste nella lavorazione.", List(taskId.value.toString))
    case other => conflict(other)

  private def materialList(materialIds: Set[MaterialId]): List[String] = materialIds.toList.map(_.value.toString).sorted

  private def manufacturingNotFound(manufacturingId: UUID): ApiFailure =
    StatusCode.NotFound -> ApiError("not-found", "La lavorazione richiesta non esiste nell'ordine.", List(manufacturingId.toString))

  private val collection = "orders"

  val create: Secured.SecuredEndpoint[OrderRequest, OrderResponse] =
    Secured.base.post
      .in(collection)
      .tag("Orders")
      .summary("Create an order")
      .in(jsonBody[OrderRequest].example(OrderRequest.example))
      .out(jsonBody[OrderResponse])

  val list: Secured.SecuredEndpoint[Unit, List[OrderResponse]] =
    Secured.base.get
      .in(collection)
      .tag("Orders")
      .summary("List every order")
      .description("Every order ever created, closed ones included. Kept for the clients written before the paged list: use `/orders/page` instead.")
      .deprecated()
      .out(jsonBody[List[OrderResponse]])

  val page: Secured.SecuredEndpoint[(ListParams, Option[String]), Page[OrderResponse]] =
    Secured.base.get
      .in(collection / "page")
      .in(ListParams.input(OrderList.Columns.all))
      .in(query[Option[String]](OrderList.statusParam).description(s"Keep one status: ${OrderList.statuses.mkString(", ")} (default: all)."))
      .tag("Orders")
      .summary("Search, sort and page the orders")
      .out(jsonBody[Page[OrderResponse]])

  val active: Secured.SecuredEndpoint[Unit, List[OrderResponse]] =
    Secured.base.get
      .in(collection / "active")
      .tag("Orders")
      .summary("List the orders in progress or suspended")
      .out(jsonBody[List[OrderResponse]])

  val nextNumber: Secured.SecuredEndpoint[Unit, NextOrderNumberResponse] =
    Secured.base.get
      .in(collection / "next-number")
      .tag("Orders")
      .summary("Preview the number of the next order")
      .description("The number the next created order would get; it is not reserved, so a concurrent creation can take it.")
      .out(jsonBody[NextOrderNumberResponse].example(NextOrderNumberResponse("ORD-2026-001")))

  val read: Secured.SecuredEndpoint[UUID, OrderResponse] =
    Secured.base.get.in(collection / path[UUID]("id")).tag("Orders").summary("Read an order").out(jsonBody[OrderResponse])

  val update: Secured.SecuredEndpoint[(UUID, OrderUpdateRequest), OrderResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id"))
      .tag("Orders")
      .summary("Update an order priority and/or work-completion deadline")
      .in(jsonBody[OrderUpdateRequest].example(OrderUpdateRequest.example))
      .out(jsonBody[OrderResponse])

  val transition: Secured.SecuredEndpoint[(UUID, TransitionRequest), OrderResponse] =
    Secured.base.post
      .in(collection / path[UUID]("id") / "transitions")
      .tag("Orders")
      .summary("Apply an order lifecycle transition (suspend, reactivate, complete, deliver, reopen)")
      .in(jsonBody[TransitionRequest].example(TransitionRequest.example))
      .out(jsonBody[OrderResponse])

  val updateTask: Secured.SecuredEndpoint[(UUID, UUID, UUID, TaskProgressUpdateRequest), OrderResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id") / "manufacturings" / path[UUID]("manufacturingId") / "tasks" / path[UUID]("taskId"))
      .tag("Orders")
      .summary("Update a scheduled task progress (completed hours) and/or its total expected hours")
      .in(jsonBody[TaskProgressUpdateRequest].example(TaskProgressUpdateRequest.example))
      .out(jsonBody[OrderResponse])

  val addManufacturing: Secured.SecuredEndpoint[(UUID, ManufacturingDto), OrderResponse] =
    Secured.base.post
      .in(collection / path[UUID]("id") / "manufacturings")
      .tag("Orders")
      .summary("Add a manufacturing to an order")
      .in(jsonBody[ManufacturingDto].example(ManufacturingDto.example))
      .out(jsonBody[OrderResponse])

  val removeManufacturing: Secured.SecuredEndpoint[(UUID, UUID), OrderResponse] =
    Secured.base.delete
      .in(collection / path[UUID]("id") / "manufacturings" / path[UUID]("manufacturingId"))
      .tag("Orders")
      .summary("Remove a manufacturing from an order")
      .out(jsonBody[OrderResponse])

  val updateManufacturing: Secured.SecuredEndpoint[(UUID, UUID, ManufacturingUpdateRequest), OrderResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id") / "manufacturings" / path[UUID]("manufacturingId"))
      .tag("Orders")
      .summary("Update a manufacturing description, work deadline and/or lifecycle status")
      .in(jsonBody[ManufacturingUpdateRequest].example(ManufacturingUpdateRequest.example))
      .out(jsonBody[OrderResponse])

  val completeManufacturing: Secured.SecuredEndpoint[(UUID, UUID), OrderResponse] =
    Secured.base.post
      .in(collection / path[UUID]("id") / "manufacturings" / path[UUID]("manufacturingId") / "complete")
      .tag("Orders")
      .summary("Complete a manufacturing together with every task still open (completing the order when it was the last open manufacturing)")
      .out(jsonBody[OrderResponse])

  val completeTask: Secured.SecuredEndpoint[(UUID, UUID, UUID), OrderResponse] =
    Secured.base.post
      .in(collection / path[UUID]("id") / "manufacturings" / path[UUID]("manufacturingId") / "tasks" / path[UUID]("taskId") / "complete")
      .tag("Orders")
      .summary(
        "Complete a task together with every open task it depends on, directly or transitively (completing the manufacturing, and the order, when " +
          "no open work is left)",
      )
      .out(jsonBody[OrderResponse])

  val addTask: Secured.SecuredEndpoint[(UUID, UUID, AddTaskRequest), OrderResponse] =
    Secured.base.post
      .in(collection / path[UUID]("id") / "manufacturings" / path[UUID]("manufacturingId") / "tasks")
      .tag("Orders")
      .summary("Add a task to a manufacturing")
      .in(jsonBody[AddTaskRequest].example(AddTaskRequest.example))
      .out(jsonBody[OrderResponse])

  val removeTask: Secured.SecuredEndpoint[(UUID, UUID, UUID), OrderResponse] =
    Secured.base.delete
      .in(collection / path[UUID]("id") / "manufacturings" / path[UUID]("manufacturingId") / "tasks" / path[UUID]("taskId"))
      .tag("Orders")
      .summary("Remove a task from a manufacturing")
      .out(jsonBody[OrderResponse])

  val updateDependencies: Secured.SecuredEndpoint[(UUID, OrderDependenciesUpdateRequest), OrderResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id") / "dependencies")
      .tag("Orders")
      .summary("Replace the dependency graph between the order manufacturings")
      .in(jsonBody[OrderDependenciesUpdateRequest].example(OrderDependenciesUpdateRequest.example))
      .out(jsonBody[OrderResponse])

  val updateTaskDependencies: Secured.SecuredEndpoint[(UUID, UUID, TaskDependenciesUpdateRequest), OrderResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id") / "manufacturings" / path[UUID]("manufacturingId") / "dependencies")
      .tag("Orders")
      .summary("Replace the task dependency graph of a manufacturing")
      .in(jsonBody[TaskDependenciesUpdateRequest].example(TaskDependenciesUpdateRequest.example))
      .out(jsonBody[OrderResponse])

  val setPreferredEmployee: Secured.SecuredEndpoint[(UUID, UUID, SetPreferredEmployeeRequest), OrderResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id") / "manufacturings" / path[UUID]("manufacturingId") / "employee")
      .tag("Orders")
      .summary("Set or clear the preferred employee for a manufacturing")
      .in(jsonBody[SetPreferredEmployeeRequest].example(SetPreferredEmployeeRequest.example))
      .out(jsonBody[OrderResponse])

  val setTaskPreferredEmployee: Secured.SecuredEndpoint[(UUID, UUID, UUID, SetPreferredEmployeeRequest), OrderResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id") / "manufacturings" / path[UUID]("manufacturingId") / "tasks" / path[UUID]("taskId") / "employee")
      .tag("Orders")
      .summary("Set or clear the preferred employee of a scheduled task")
      .in(jsonBody[SetPreferredEmployeeRequest].example(SetPreferredEmployeeRequest.example))
      .out(jsonBody[OrderResponse])

  val setMaterials: Secured.SecuredEndpoint[(UUID, UUID, MaterialsUpdateRequest), OrderResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id") / "manufacturings" / path[UUID]("manufacturingId") / "materials")
      .tag("Orders")
      .summary("Replace the materials of a manufacturing (a missing unit price keeps the frozen one, or freezes the material's customer price)")
      .in(jsonBody[MaterialsUpdateRequest].example(MaterialsUpdateRequest.example))
      .out(jsonBody[OrderResponse])

  val delete: Secured.SecuredEndpoint[(UUID, Option[String]), Unit] =
    Secured.base.delete
      .in(collection / path[UUID]("id"))
      .in(query[Option[String]]("reason"))
      .tag("Orders")
      .summary("Cancel and remove an order")
      .out(statusCode(StatusCode.NoContent))

  def endpoints: List[AnyEndpoint] =
    List(
      create,
      list,
      page,
      active,
      nextNumber,
      read,
      update,
      transition,
      updateTask,
      addManufacturing,
      removeManufacturing,
      updateManufacturing,
      completeManufacturing,
      completeTask,
      updateDependencies,
      updateTaskDependencies,
      addTask,
      removeTask,
      setPreferredEmployee,
      setTaskPreferredEmployee,
      setMaterials,
      delete,
    )

  def routes(
      store: OrderApp.Store,
      customers: CustomerApp.Store,
      tasks: TaskApp.Store,
      employees: EmployeeApp.Store,
      materials: MaterialApp.Store,
      clock: PlanningClock,
      security: ApiSecurity,
  ): List[ServerEndpoint[Any, IO]] =
    val orders = Orders(store, materials)
    List(
      security.secure(create, Role.Operator)(createLogic(orders, customers, tasks, clock)),
      security.secure(list, Role.Viewer)(_ => listLogic(orders)),
      // Before `read`, whose `{id}` segment would otherwise be tried on "page", "active" and "next-number".
      security.secure(page, Role.Viewer)(pageLogic(store, customers, materials)),
      security.secure(active, Role.Viewer)(_ => activeLogic(orders)),
      security.secure(nextNumber, Role.Operator)(_ => nextNumberLogic(orders, clock)),
      security.secure(read, Role.Viewer)(respondWith(orders, _)),
      security.secure(update, Role.Operator)(updateLogic(orders)),
      security.secure(transition, Role.Operator)(transitionLogic(orders)),
      security.secure(updateTask, Role.Operator)(updateTaskLogic(orders)),
      security.secure(addManufacturing, Role.Operator)(addManufacturingLogic(orders, tasks)),
      security.secure(removeManufacturing, Role.Operator)(removeManufacturingLogic(orders)),
      security.secure(updateManufacturing, Role.Operator)(updateManufacturingLogic(orders)),
      security.secure(completeManufacturing, Role.Operator)(completeManufacturingLogic(orders)),
      security.secure(completeTask, Role.Operator)(completeTaskLogic(orders)),
      security.secure(updateDependencies, Role.Operator)(updateDependenciesLogic(orders)),
      security.secure(updateTaskDependencies, Role.Operator)(updateTaskDependenciesLogic(orders)),
      security.secure(addTask, Role.Operator)(addTaskLogic(orders, tasks)),
      security.secure(removeTask, Role.Operator)(removeTaskLogic(orders)),
      security.secure(setPreferredEmployee, Role.Operator)(setPreferredEmployeeLogic(orders, employees)),
      security.secure(setTaskPreferredEmployee, Role.Operator)(setTaskPreferredEmployeeLogic(orders, employees)),
      security.secure(setMaterials, Role.Operator)(setMaterialsLogic(orders)),
      security.secure(delete, Role.Admin)(deleteLogic(orders)),
    )
  end routes

  /** The order backend plus the warehouse materials, whose master data the responses show and against which material lines are checked. */
  private final case class Orders(store: OrderApp.Store, materials: MaterialApp.Store)

  // Unexpected failures are answered by the safety net of `ApiSecurity.secure`.

  private def createLogic(
      orders: Orders,
      customers: CustomerApp.Store,
      tasks: TaskApp.Store,
      clock: PlanningClock,
  )(request: OrderRequest): IO[Either[ApiFailure, OrderResponse]] =
    (IO.randomUUID, clock.today).flatMapN { (id, today) =>
      // The number is assigned by the server, from the current business year.
      OrderApp.withNextNumber(orders.store, today.getYear) { number =>
        withCatalog(orders, request.materialIds) { catalog =>
          // Reading the request draws the ids of its manufacturings.
          IO(request.toDomain(id, number, () => UUID.randomUUID().nn, catalog)).flatMap(_.toEither match
            case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
            case Right((data, promised)) =>
              validateReferences(customers, tasks, data).flatMap {
                case Some(failure) => IO.pure(failure.asLeft)
                case None =>
                  OrderApp.create(orders.store, data, promised).flatMap {
                    case Left(error) => IO.pure(conflict(error).asLeft)
                    case Right(()) => respondWith(orders, id)
                  }
              })
        }
      }
    }

  /** Verifies the referenced customer and catalog task ids exist before creating the order. */
  private def validateReferences(customers: CustomerApp.Store, tasks: TaskApp.Store, data: OrderData): IO[Option[ApiFailure]] =
    val taskIds = data.setOfManufacturing.toList.flatMap(_.info.tasks.toList.map(_.taskId)).distinct
    for
      customerOk <- CustomerApp.exists(customers, data.customerId)
      missingTasks <- TaskApp.getMany(tasks, taskIds).map(found => taskIds.filterNot(found.contains))
    yield
      if !customerOk then Some(ApiError.notFound("Il cliente richiesto non esiste.", List(data.customerId.toString)))
      else if missingTasks.nonEmpty then Some(ApiError.notFound("Una o più task richieste non esistono.", missingTasks.map(_.toString)))
      else None

  /** The warehouse materials with these ids, active or archived; ids of unknown materials are left out. */
  private def loadMaterials(materials: MaterialApp.Store, ids: List[MaterialId]): IO[Map[MaterialId, StoredMaterial]] =
    MaterialApp.findMany(materials, ids.distinct)

  /** Runs `body` with the catalog of the warehouse materials a request names. */
  private def withCatalog(orders: Orders, ids: List[MaterialId])(
      body: MaterialCatalog => IO[Either[ApiFailure, OrderResponse]],
  ): IO[Either[ApiFailure, OrderResponse]] =
    loadMaterials(orders.materials, ids).flatMap(found => body(MaterialCatalog(found)))

  private def nextNumberLogic(orders: Orders, clock: PlanningClock): IO[Either[ApiFailure, NextOrderNumberResponse]] =
    clock.today.flatMap(today => OrderApp.nextNumber(orders.store, today.getYear)).map(number => NextOrderNumberResponse(number).asRight)

  private def listLogic(orders: Orders): IO[Either[ApiFailure, List[OrderResponse]]] =
    OrderApp.list(orders.store).flatMap(responses(orders.materials, _)).map(_.asRight)

  private def activeLogic(orders: Orders): IO[Either[ApiFailure, List[OrderResponse]]] =
    OrderApp.listActive(orders.store).flatMap(responses(orders.materials, _)).map(_.asRight)

  /** The responses of `orders`, with the master data of their materials read in a single query. */
  private def responses(materials: MaterialApp.Store, orders: List[Order]): IO[List[OrderResponse]] =
    loadMaterials(materials, orders.flatMap(OrderResponse.materialIds)).map(found => orders.flatMap(OrderResponse.fromDomain(_, found)))

  /** One page of the orders. They are searched and sorted without the data of their materials, which is read for the orders of the page only. */
  private[rstmanager] def pageLogic(store: OrderApp.Store, customers: CustomerApp.Store, materials: MaterialApp.Store)(
      params: ListParams,
      status: Option[String],
  ): IO[Either[ApiFailure, Page[OrderResponse]]] =
    (params.toQuery(OrderList.Columns.all), validStatus(status)).tupled.toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right((query, wanted)) =>
        for
          all <- OrderApp.list(store)
          names <- CustomerApp.list(customers).map(_.map(customer => customer.id.value -> customerName(customer)).toMap)
          found = OrderList.page(all.flatMap(OrderResponse.fromDomain(_, Map.empty)), wanted, query, names)
          byId = all.flatMap(order => order.orderData.map(_.id.value -> order)).toMap
          items <- responses(materials, found.items.flatMap(item => byId.get(item.id)))
        yield found.copy(items = items).asRight

  private def customerName(customer: Customer): String = OrderList.customerName(CustomerResponse.fromDomain(customer))

  private def validStatus(status: Option[String]): ValidatedNec[String, Option[String]] =
    status.traverse { wanted =>
      Validated.condNec(
        OrderList.statuses.contains(wanted),
        wanted,
        s"${OrderList.statusParam}: stato '$wanted' sconosciuto (ammessi: ${OrderList.statuses.mkString(", ")})",
      )
    }

  private def updateLogic(orders: Orders)(id: UUID, request: OrderUpdateRequest): IO[Either[ApiFailure, OrderResponse]] =
    request.toCommands.toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(commands) => runCommands(orders, id, commands)

  private def transitionLogic(orders: Orders)(id: UUID, request: TransitionRequest): IO[Either[ApiFailure, OrderResponse]] =
    request.toCommand.toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(command) => runCommands(orders, id, List(command))

  private def updateTaskLogic(
      orders: Orders,
  )(id: UUID, manufacturingId: UUID, taskId: UUID, request: TaskProgressUpdateRequest): IO[Either[ApiFailure, OrderResponse]] =
    request.toCommands(manufacturingId, taskId).toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(commands) => runCommands(orders, id, commands)

  private def addManufacturingLogic(
      orders: Orders,
      tasks: TaskApp.Store,
  )(id: UUID, request: ManufacturingDto): IO[Either[ApiFailure, OrderResponse]] =
    IO.randomUUID.flatMap { manufacturingId =>
      withCatalog(orders, request.materialIds) { catalog =>
        request.toDomain("manufacturing", manufacturingId, catalog).toEither match
          case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
          case Right(manufacturing) =>
            validateTaskIds(tasks, manufacturing.info.tasks.toList.map(_.taskId)).flatMap {
              case Some(failure) => IO.pure(failure.asLeft)
              case None => runCommands(orders, id, List(OrderService.Command.AddManufacturing(manufacturing)))
            }
      }
    }

  private def removeManufacturingLogic(orders: Orders)(id: UUID, manufacturingId: UUID): IO[Either[ApiFailure, OrderResponse]] =
    runCommands(orders, id, List(OrderService.Command.RemoveManufacturing(ScheduledManufacturingId(manufacturingId))))

  private def updateManufacturingLogic(
      orders: Orders,
  )(id: UUID, manufacturingId: UUID, request: ManufacturingUpdateRequest): IO[Either[ApiFailure, OrderResponse]] =
    def run(wholeUnitMaterials: Set[MaterialId]): IO[Either[ApiFailure, OrderResponse]] =
      request.toCommands(manufacturingId, wholeUnitMaterials).toEither match
        case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
        case Right(commands) => runCommands(orders, id, commands)
    // A new multiplier rounds the rescaled materials counted in whole units up to a whole unit: which ones they are, only the warehouse knows. An
    // unknown order or manufacturing finds none, and the command itself then reports it.
    if request.quantity.isEmpty || request.toCommands(manufacturingId, Set.empty).isInvalid then run(Set.empty)
    else
      OrderApp.get(orders.store, OrderId(id)).flatMap { order =>
        val materialIds = order
          .flatMap(_.orderData)
          .flatMap(_.setOfManufacturing.find(_.info.id == ScheduledManufacturingId(manufacturingId)))
          .toList
          .flatMap(_.info.materials.map(_.materialId))
        withCatalog(orders, materialIds)(catalog => run(catalog.wholeUnitMaterials))
      }
  end updateManufacturingLogic

  /** Completes a manufacturing with its open tasks; an unknown order or manufacturing is answered with 404. */
  private def completeManufacturingLogic(orders: Orders)(id: UUID, manufacturingId: UUID): IO[Either[ApiFailure, OrderResponse]] =
    OrderApp.get(orders.store, OrderId(id)).flatMap {
      case None => IO.pure(ApiError.notFound("L'ordine richiesto non esiste.", List(id.toString)).asLeft)
      case Some(_) =>
        val command = OrderService.Command.CompleteManufacturing(ScheduledManufacturingId(manufacturingId))
        runCommandsWith(orders, id, List(command), completeManufacturingConflict)
    }

  /** Completes a task with its open prerequisites; an unknown order, manufacturing or task is answered with 404. */
  private def completeTaskLogic(orders: Orders)(id: UUID, manufacturingId: UUID, taskId: UUID): IO[Either[ApiFailure, OrderResponse]] =
    OrderApp.get(orders.store, OrderId(id)).flatMap {
      case None => IO.pure(ApiError.notFound("L'ordine richiesto non esiste.", List(id.toString)).asLeft)
      case Some(_) =>
        val command = OrderService.Command.CompleteTaskWithDependencies(ScheduledManufacturingId(manufacturingId), ScheduledTaskId(taskId))
        runCommandsWith(orders, id, List(command), completeTaskConflict)
    }

  /**
   * Replaces the materials of a manufacturing. The lines are checked against the warehouse (see [[MaterialCatalog]]) and against the materials the
   * manufacturing already has: those may keep an archived material, and a line without a price keeps its frozen one.
   */
  private def setMaterialsLogic(
      orders: Orders,
  )(id: UUID, manufacturingId: UUID, request: MaterialsUpdateRequest): IO[Either[ApiFailure, OrderResponse]] =
    OrderApp.get(orders.store, OrderId(id)).flatMap {
      case None => IO.pure(ApiError.notFound("L'ordine richiesto non esiste.", List(id.toString)).asLeft)
      case Some(order) =>
        order.orderData.flatMap(_.setOfManufacturing.find(_.info.id == ScheduledManufacturingId(manufacturingId))) match
          case None => IO.pure(manufacturingNotFound(manufacturingId).asLeft)
          case Some(manufacturing) =>
            withCatalog(orders, request.materialIds) { catalog =>
              request.toCommand(manufacturingId, catalog, manufacturing.info.materials).toEither match
                case Left(errors) => IO.pure(WarehouseHttpSupport.validation(errors).asLeft)
                case Right(command) => runCommandsWith(orders, id, List(command), materialsConflict)
            }
    }

  private def updateDependenciesLogic(
      orders: Orders,
  )(id: UUID, request: OrderDependenciesUpdateRequest): IO[Either[ApiFailure, OrderResponse]] =
    request.toCommand.toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(command) => runCommands(orders, id, List(command))

  private def updateTaskDependenciesLogic(
      orders: Orders,
  )(id: UUID, manufacturingId: UUID, request: TaskDependenciesUpdateRequest): IO[Either[ApiFailure, OrderResponse]] =
    request.toCommand(manufacturingId).toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(command) => runCommands(orders, id, List(command))

  private def addTaskLogic(
      orders: Orders,
      tasks: TaskApp.Store,
  )(id: UUID, manufacturingId: UUID, request: AddTaskRequest): IO[Either[ApiFailure, OrderResponse]] =
    validateTaskIds(tasks, (request.taskId :: request.dependsOn).map(TaskId(_))).flatMap {
      case Some(failure) => IO.pure(failure.asLeft)
      case None =>
        IO.randomUUID.flatMap { taskInstanceId =>
          request.toCommand(manufacturingId, taskInstanceId).toEither match
            case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
            case Right(command) => runCommands(orders, id, List(command))
        }
    }

  private def removeTaskLogic(orders: Orders)(id: UUID, manufacturingId: UUID, taskId: UUID): IO[Either[ApiFailure, OrderResponse]] =
    runCommands(orders, id, List(OrderService.Command.RemoveManufacturingTask(ScheduledManufacturingId(manufacturingId), ScheduledTaskId(taskId))))

  /** Verifies every referenced catalog task id exists, returning a not-found failure listing the missing ones. */
  private def validateTaskIds(tasks: TaskApp.Store, taskIds: List[TaskId]): IO[Option[ApiFailure]] =
    TaskApp.getMany(tasks, taskIds.distinct).map(found => taskIds.distinct.filterNot(found.contains)).map { missing =>
      if missing.nonEmpty then Some(ApiError.notFound("Una o più task richieste non esistono.", missing.map(_.toString))) else None
    }

  private def setPreferredEmployeeLogic(
      orders: Orders,
      employees: EmployeeApp.Store,
  )(id: UUID, manufacturingId: UUID, request: SetPreferredEmployeeRequest): IO[Either[ApiFailure, OrderResponse]] =
    withExistingEmployee(employees, request.employeeId) {
      runCommands(orders, id, List(request.toCommand(manufacturingId)))
    }

  private def setTaskPreferredEmployeeLogic(
      orders: Orders,
      employees: EmployeeApp.Store,
  )(id: UUID, manufacturingId: UUID, taskId: UUID, request: SetPreferredEmployeeRequest): IO[Either[ApiFailure, OrderResponse]] =
    withExistingEmployee(employees, request.employeeId) {
      runCommands(orders, id, List(request.toTaskCommand(manufacturingId, taskId)))
    }

  /** Runs `body` after verifying the referenced employee exists; a `None` employee (clearing the preference) needs no check. */
  private def withExistingEmployee(
      employees: EmployeeApp.Store,
      employeeId: Option[UUID],
  )(body: IO[Either[ApiFailure, OrderResponse]]): IO[Either[ApiFailure, OrderResponse]] =
    employeeId match
      case None => body
      case Some(empId) =>
        EmployeeApp.exists(employees, EmployeeId(empId)).flatMap {
          case false => IO.pure(ApiError.notFound("Il dipendente richiesto non esiste.", List(empId.toString)).asLeft)
          case true => body
        }

  private def deleteLogic(orders: Orders)(id: UUID, reason: Option[String]): IO[Either[ApiFailure, Unit]] =
    reason.traverse(_.refineValidatedNec[CancellationReason]).toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(cancellationReason) =>
        OrderApp
          .delete(orders.store, OrderId(id), cancellationReason)
          .map(_.leftMap {
            case OrderError.NoSuchOrder => ApiError.notFound("L'ordine richiesto non esiste.", List(id.toString))
            case error => conflict(error)
          })

  /** Applies commands in order, stopping at the first rejection, then returns the resulting order. */
  private def runCommands(orders: Orders, id: UUID, commands: List[OrderService.Command]): IO[Either[ApiFailure, OrderResponse]] =
    runCommandsWith(orders, id, commands, conflict)

  /** Like [[runCommands]], answering a rejection with `rejected`. */
  private def runCommandsWith(
      orders: Orders,
      id: UUID,
      commands: List[OrderService.Command],
      rejected: OrderError => ApiFailure,
  ): IO[Either[ApiFailure, OrderResponse]] =
    val applied = commands.foldLeft(IO.pure(().asRight[ApiFailure])) { (acc, command) =>
      acc.flatMap {
        case Left(failure) => IO.pure(failure.asLeft)
        case Right(()) =>
          OrderApp.command(orders.store, OrderId(id), command).map(_.leftMap(rejected))
      }
    }
    applied.flatMap {
      case Left(failure) => IO.pure(failure.asLeft)
      case Right(()) => respondWith(orders, id)
    }
  end runCommandsWith

  /** The current order, with the master data of the warehouse materials its materials name. */
  private def respondWith(orders: Orders, id: UUID): IO[Either[ApiFailure, OrderResponse]] =
    OrderApp
      .get(orders.store, OrderId(id))
      .flatMap(_.traverse(order => loadMaterials(orders.materials, OrderResponse.materialIds(order)).tupleLeft(order)))
      .map(
        _.flatMap((order, materials) => OrderResponse.fromDomain(order, materials))
          .toRight(ApiError.notFound("L'ordine richiesto non esiste.", List(id.toString))),
      )
end OrderHttpApi
