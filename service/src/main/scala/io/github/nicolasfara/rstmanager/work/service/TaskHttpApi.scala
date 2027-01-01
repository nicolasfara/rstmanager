package io.github.nicolasfara.rstmanager.work.service

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.WorkDtos
import io.github.nicolasfara.rstmanager.api.list.{ EmployeeList, Page, TaskList }
import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.hr.service.{ EmployeeApp, EmployeeHttpApi }
import io.github.nicolasfara.rstmanager.hr.service.EmployeeHttpApi.given
import io.github.nicolasfara.rstmanager.service.auth.Role
import io.github.nicolasfara.rstmanager.service.http.{ ApiError, ApiSecurity, ListParams, Secured }
import io.github.nicolasfara.rstmanager.service.http.ListParams.given
import io.github.nicolasfara.rstmanager.work.domain.task.{ Task, TaskError, TaskId }

import cats.data.ValidatedNec
import cats.effect.IO
import cats.syntax.all.*
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.json.circe.*
import sttp.tapir.server.ServerEndpoint

/** JSON DTOs, tapir endpoints, and http4s server logic for the task catalog CRUD API. */
object TaskHttpApi:
  export io.github.nicolasfara.rstmanager.api.WorkDtos.{ TaskRequest, TaskResponse }

  import ApiError.ApiFailure

  given taskRequestOps: AnyRef with
    extension (dto: TaskRequest)
      def toDomain(id: UUID): ValidatedNec[String, Task] =
        import dto.*
        Task.createTask(TaskId(id), name, description, requiredMinutes, defaultEmployeeId.map(EmployeeId(_)))

  given taskRequestCompanionOps: AnyRef with
    extension (companion: WorkDtos.TaskRequest.type) def example: TaskRequest = TaskRequest("Cutting", Some("Cut raw material to size"), 480, None)

  given taskResponseCompanionOps: AnyRef with
    extension (companion: WorkDtos.TaskResponse.type)
      def fromDomain(task: Task): TaskResponse =
        TaskResponse(task.id.value, task.name, task.taskDescription, task.requiredDuration.value, task.defaultEmployeeId.map(_.value))

  /** The answer to a rejected command on task `id`. */
  private[service] def failure(error: TaskError, id: UUID): ApiFailure = error match
    case TaskError.TaskAlreadyExists => ApiError.conflict("task-already-exists", "Esiste già una task con questo id.", Nil)
    case TaskError.TaskNotFound => ApiError.notFound("La task richiesta non esiste.", List(id.toString))
    case TaskError.TaskIdMismatch => ApiError.conflict("task-id-mismatch", "L'id della task non corrisponde alla task indicata nel percorso.", Nil)

  given Schema[TaskRequest] = Schema.derived
  given Schema[TaskResponse] = Schema.derived

  private val collection = "tasks"

  val create: Secured.SecuredEndpoint[TaskRequest, TaskResponse] =
    Secured.base.post
      .in(collection)
      .tag("Tasks")
      .summary("Create a task")
      .in(jsonBody[TaskRequest].example(TaskRequest.example))
      .out(jsonBody[TaskResponse])

  val list: Secured.SecuredEndpoint[ListParams, Page[TaskResponse]] =
    Secured.base.get
      .in(collection)
      .in(ListParams.input(TaskList.Columns.all))
      .tag("Tasks")
      .summary("List the tasks: search, sort and page them, by name unless sorted")
      .out(jsonBody[Page[TaskResponse]])

  val read: Secured.SecuredEndpoint[UUID, TaskResponse] =
    Secured.base.get.in(collection / path[UUID]("id")).tag("Tasks").summary("Read a task").out(jsonBody[TaskResponse])

  val update: Secured.SecuredEndpoint[(UUID, TaskRequest), TaskResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id"))
      .tag("Tasks")
      .summary("Replace a task")
      .in(jsonBody[TaskRequest].example(TaskRequest.example))
      .out(jsonBody[TaskResponse])

  val delete: Secured.SecuredEndpoint[UUID, Unit] =
    Secured.base.delete.in(collection / path[UUID]("id")).tag("Tasks").summary("Delete a task").out(statusCode(StatusCode.NoContent))

  def endpoints: List[AnyEndpoint] = List(create, list, read, update, delete)

  def routes(
      store: TaskApp.Store,
      manufacturings: ManufacturingApp.Store,
      employees: EmployeeApp.Store,
      security: ApiSecurity,
  ): List[ServerEndpoint[Any, IO]] = List(
    security.secure(create, Role.Admin)(createLogic(store)),
    security.secure(list, Role.Viewer)(listLogic(store, employees)),
    security.secure(read, Role.Viewer)(readLogic(store)),
    security.secure(update, Role.Admin)(updateLogic(store)),
    security.secure(delete, Role.Admin)(deleteLogic(store, manufacturings)),
  )

  // Unexpected failures are answered by the safety net of `ApiSecurity.secure`.

  private def createLogic(store: TaskApp.Store)(request: TaskRequest): IO[Either[ApiFailure, TaskResponse]] =
    IO.randomUUID.flatMap { id =>
      request.toDomain(id).toEither match
        case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
        case Right(task) => TaskApp.create(store, task).map(_.bimap(failure(_, id), _ => TaskResponse.fromDomain(task)))
    }

  /** One page of the tasks, searched and sorted by the names of their default employees too. */
  private[rstmanager] def listLogic(store: TaskApp.Store, employees: EmployeeApp.Store)(
      params: ListParams,
  ): IO[Either[ApiFailure, Page[TaskResponse]]] =
    params.toQuery(TaskList.Columns.all).toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(query) =>
        for
          tasks <- TaskApp.list(store)
          names <- EmployeeApp
            .list(employees)
            .map(_.map(employee => employee.id.value -> EmployeeList.employeeName(EmployeeHttpApi.EmployeeResponse.fromDomain(employee))).toMap)
        yield TaskList.page(tasks.map(TaskResponse.fromDomain), query, names).asRight

  private def readLogic(store: TaskApp.Store)(id: UUID): IO[Either[ApiFailure, TaskResponse]] =
    TaskApp.get(store, TaskId(id)).map(_.map(TaskResponse.fromDomain).toRight(ApiError.notFound("La task richiesta non esiste.", List(id.toString))))

  private def updateLogic(store: TaskApp.Store)(id: UUID, request: TaskRequest): IO[Either[ApiFailure, TaskResponse]] =
    request.toDomain(id).toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(task) => TaskApp.update(store, task).map(_.bimap(failure(_, id), _ => TaskResponse.fromDomain(task)))

  private def deleteLogic(store: TaskApp.Store, manufacturings: ManufacturingApp.Store)(id: UUID): IO[Either[ApiFailure, Unit]] =
    ManufacturingApp.findByTaskId(manufacturings, TaskId(id)).flatMap {
      case usedBy if usedBy.nonEmpty =>
        val details = usedBy.map(manufacturing => s"${manufacturing.code} - ${manufacturing.name}")
        IO.pure(ApiError.conflict("task-in-use", "Il task è usato da una o più lavorazioni a catalogo.", details).asLeft)
      case _ => TaskApp.delete(store, TaskId(id)).map(_.leftMap(failure(_, id)))
    }
end TaskHttpApi
