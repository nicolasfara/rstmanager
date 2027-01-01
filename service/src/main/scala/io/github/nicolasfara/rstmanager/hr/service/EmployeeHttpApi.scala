package io.github.nicolasfara.rstmanager.hr.service

import java.time.LocalDate
import java.util.UUID

import io.github.nicolasfara.rstmanager.api.HrDtos
import io.github.nicolasfara.rstmanager.api.list.{ EmployeeList, Page }
import io.github.nicolasfara.rstmanager.hr.domain.*
import io.github.nicolasfara.rstmanager.service.auth.Role
import io.github.nicolasfara.rstmanager.service.http.{ ApiError, ApiSecurity, ListParams, Secured }
import io.github.nicolasfara.rstmanager.service.http.ListParams.given
import io.github.nicolasfara.rstmanager.service.http.RequestParsing.{
  formatCalendarDay as formatDate,
  normalizeKind,
  parseCalendarDay as parseDate,
  required,
}

import cats.data.{ NonEmptyChain, ValidatedNec }
import cats.effect.IO
import cats.syntax.all.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.cats.*
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.json.circe.*
import sttp.tapir.server.ServerEndpoint

/** JSON DTOs, tapir endpoints, and http4s server logic for the employee CRUD API. */
object EmployeeHttpApi:
  export io.github.nicolasfara.rstmanager.api.HrDtos.{ EmployeeContractDto, EmployeeRequest, EmployeeResponse, HoursOverrideDto }

  import ApiError.ApiFailure

  given employeeContractDtoOps: AnyRef with
    extension (dto: EmployeeContractDto)
      def toDomain(path: String): ValidatedNec[String, Contract] =
        import dto.*
        normalizeKind(kind) match
          case "full_time" | "fulltime" => parseDate(startDate, s"$path.startDate").map(Contract.createFullTime)
          case "fixed_term" | "fixedterm" =>
            (parseDate(startDate, s"$path.startDate"), required(endDate, s"$path.endDate").andThen(parseDate(_, s"$path.endDate")))
              .mapN((_, _))
              .andThen { case (start, end) => Contract.createFixedTerm(start, end) }
          case "part_time" | "parttime" =>
            (parseDate(startDate, s"$path.startDate"), required(weeklyHours, s"$path.weeklyHours"))
              .mapN((_, _))
              .andThen { case (start, hours) => Contract.createPartTime(start, hours) }
          case other => s"$path.kind '$other' non è un valore ammesso: usa full_time, fixed_term oppure part_time.".invalidNec

  given employeeContractDtoCompanionOps: AnyRef with
    extension (companion: HrDtos.EmployeeContractDto.type)
      def example: EmployeeContractDto =
        EmployeeContractDto("full_time", "2026-01-01T00:00:00.000Z", None, None)

      def fromDomain(contract: Contract): EmployeeContractDto = contract match
        case Contract.FullTime(startDate) => EmployeeContractDto("full_time", formatDate(startDate), None, None)
        case Contract.FixedTerm(startDate, endDate) => EmployeeContractDto("fixed_term", formatDate(startDate), Some(formatDate(endDate)), None)
        case Contract.PartTime(startDate, weeklyHours) => EmployeeContractDto("part_time", formatDate(startDate), None, Some(weeklyHours.value))

  given hoursOverrideDtoOps: AnyRef with
    extension (dto: HoursOverrideDto)
      def toDomain(path: String): ValidatedNec[String, HoursOverride] =
        import dto.*
        normalizeKind(kind) match
          case "working_day" | "workingday" =>
            (
              required(hours, s"$path.hours").andThen(DailyHours.validatedNec),
              reason.traverse(_.refineValidatedNec[OverrideReason]),
              required(day, s"$path.day").andThen(parseDate(_, s"$path.day")),
            ).mapN(WorkingDayOverride.apply)
          case "vacation" =>
            (
              required(startDate, s"$path.startDate").andThen(parseDate(_, s"$path.startDate")),
              required(endDate, s"$path.endDate").andThen(parseDate(_, s"$path.endDate")),
            ).mapN((_, _)).andThen { case (start, end) => VacationOverride.createVacationOverride(start, end) }
          case other => s"$path.kind '$other' non è un valore ammesso: usa working_day oppure vacation.".invalidNec

  given hoursOverrideDtoCompanionOps: AnyRef with
    extension (companion: HrDtos.HoursOverrideDto.type)
      def example: HoursOverrideDto =
        HoursOverrideDto("working_day", Some(6), Some("Reduced shift"), Some("2026-06-15T00:00:00.000Z"), None, None)

      def fromDomain(hoursOverride: HoursOverride): HoursOverrideDto = hoursOverride match
        case WorkingDayOverride(hours, reason, day) =>
          HoursOverrideDto("working_day", Some(hours.value), reason.map(r => r: String), Some(formatDate(day)), None, None)
        case VacationOverride(firstDay, lastDay) =>
          HoursOverrideDto("vacation", None, None, None, Some(formatDate(firstDay)), Some(formatDate(lastDay)))

  given employeeRequestOps: AnyRef with
    extension (dto: EmployeeRequest)
      def toDomain(id: UUID): ValidatedNec[String, Employee] =
        import dto.*
        (
          contract.toDomain("contract"),
          overrides.zipWithIndex.traverse { case (dto, index) => dto.toDomain(s"overrides[$index]") },
        ).mapN((_, _)).andThen { case (employmentContract, hoursOverrides) =>
          Employee.createEmployee(EmployeeId(id), name, surname, employmentContract, budgetWeeklyHours, hoursOverrides)
        }

  given employeeRequestCompanionOps: AnyRef with
    extension (companion: HrDtos.EmployeeRequest.type)
      def example: EmployeeRequest =
        EmployeeRequest("Mario", "Rossi", EmployeeContractDto.example, 40, List(HoursOverrideDto.example))

  given employeeResponseCompanionOps: AnyRef with
    extension (companion: HrDtos.EmployeeResponse.type)
      def fromDomain(employee: Employee): EmployeeResponse =
        EmployeeResponse(
          employee.id.value,
          employee.info.name,
          employee.info.surname,
          EmployeeContractDto.fromDomain(employee.contract),
          employee.budgetHours.default.value,
          employee.budgetHours.overrides.map(HoursOverrideDto.fromDomain),
        )

  /** The answer to a rejected command on employee `id`. */
  private[service] def failure(error: EmployeeError, id: UUID): ApiFailure = error match
    case EmployeeError.EmployeeAlreadyExists => ApiError.conflict("employee-already-exists", "Esiste già un dipendente con questo id.", Nil)
    case EmployeeError.EmployeeNotFound => ApiError.notFound("Il dipendente richiesto non esiste.", List(id.toString))
    case EmployeeError.ConflictingHoursOverrides =>
      ApiError.validation(
        NonEmptyChain.one(
          "Le variazioni di orario sono in conflitto: due ferie si sovrappongono, un giorno lavorativo cade dentro le ferie, oppure un giorno ha due variazioni.",
        ),
      )
    case EmployeeError.EmployeeIdMismatch =>
      ApiError.conflict("employee-id-mismatch", "L'id del dipendente non corrisponde al dipendente indicato nel percorso.", Nil)

  given Schema[EmployeeContractDto] = Schema.derived
  given Schema[HoursOverrideDto] = Schema.derived
  given Schema[EmployeeRequest] = Schema.derived
  given Schema[EmployeeResponse] = Schema.derived

  private val collection = "employees"

  val create: Secured.SecuredEndpoint[EmployeeRequest, EmployeeResponse] =
    Secured.base.post
      .in(collection)
      .tag("Employees")
      .summary("Create an employee")
      .in(jsonBody[EmployeeRequest].example(EmployeeRequest.example))
      .out(jsonBody[EmployeeResponse])

  val list: Secured.SecuredEndpoint[ListParams, Page[EmployeeResponse]] =
    Secured.base.get
      .in(collection)
      .in(ListParams.input(EmployeeList.Columns.all))
      .tag("Employees")
      .summary("List the employees: search, sort and page them, by name unless sorted")
      .out(jsonBody[Page[EmployeeResponse]])

  val read: Secured.SecuredEndpoint[UUID, EmployeeResponse] =
    Secured.base.get.in(collection / path[UUID]("id")).tag("Employees").summary("Read an employee").out(jsonBody[EmployeeResponse])

  val update: Secured.SecuredEndpoint[(UUID, EmployeeRequest), EmployeeResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id"))
      .tag("Employees")
      .summary("Replace an employee")
      .in(jsonBody[EmployeeRequest].example(EmployeeRequest.example))
      .out(jsonBody[EmployeeResponse])

  val delete: Secured.SecuredEndpoint[UUID, Unit] =
    Secured.base.delete.in(collection / path[UUID]("id")).tag("Employees").summary("Delete an employee").out(statusCode(StatusCode.NoContent))

  def endpoints: List[AnyEndpoint] = List(create, list, read, update, delete)

  def routes(store: EmployeeApp.Store, security: ApiSecurity): List[ServerEndpoint[Any, IO]] = List(
    security.secure(create, Role.Admin)(createLogic(store)),
    security.secure(list, Role.Viewer)(listLogic(store)),
    security.secure(read, Role.Viewer)(readLogic(store)),
    security.secure(update, Role.Admin)(updateLogic(store)),
    security.secure(delete, Role.Admin)(deleteLogic(store)),
  )

  // Unexpected failures are answered by the safety net of `ApiSecurity.secure`.

  private def createLogic(store: EmployeeApp.Store)(request: EmployeeRequest): IO[Either[ApiFailure, EmployeeResponse]] =
    IO.randomUUID.flatMap { id =>
      request.toDomain(id).toEither match
        case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
        case Right(employee) => EmployeeApp.create(store, employee).map(_.bimap(failure(_, id), _ => EmployeeResponse.fromDomain(employee)))
    }

  private[rstmanager] def listLogic(store: EmployeeApp.Store)(params: ListParams): IO[Either[ApiFailure, Page[EmployeeResponse]]] =
    params.toQuery(EmployeeList.Columns.all).toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(query) => EmployeeApp.list(store).map(found => EmployeeList.page(found.map(EmployeeResponse.fromDomain), query).asRight)

  private def readLogic(store: EmployeeApp.Store)(id: UUID): IO[Either[ApiFailure, EmployeeResponse]] =
    EmployeeApp
      .get(store, EmployeeId(id))
      .map(_.map(EmployeeResponse.fromDomain).toRight(ApiError.notFound("Il dipendente richiesto non esiste.", List(id.toString))))

  private def updateLogic(store: EmployeeApp.Store)(id: UUID, request: EmployeeRequest): IO[Either[ApiFailure, EmployeeResponse]] =
    request.toDomain(id).toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(employee) => EmployeeApp.update(store, employee).map(_.bimap(failure(_, id), _ => EmployeeResponse.fromDomain(employee)))

  private def deleteLogic(store: EmployeeApp.Store)(id: UUID): IO[Either[ApiFailure, Unit]] =
    EmployeeApp.delete(store, EmployeeId(id)).map(_.leftMap(failure(_, id)))
end EmployeeHttpApi
