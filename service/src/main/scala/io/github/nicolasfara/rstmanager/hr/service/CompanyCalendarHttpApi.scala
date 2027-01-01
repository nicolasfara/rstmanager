package io.github.nicolasfara.rstmanager.hr.service

import java.util.{ Locale, UUID }

import io.github.nicolasfara.rstmanager.hr.domain.calendar.*
import io.github.nicolasfara.rstmanager.service.auth.Role
import io.github.nicolasfara.rstmanager.service.http.{ ApiError, ApiSecurity, Secured }
import io.github.nicolasfara.rstmanager.service.http.RequestParsing.{ formatCalendarDay as formatDate, parseCalendarDay as parseDate, required }

import cats.data.ValidatedNec
import cats.effect.IO
import cats.syntax.all.*
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.json.circe.*
import sttp.tapir.server.ServerEndpoint

/** JSON DTOs, tapir endpoints, and http4s server logic for the company calendar closures API. */
object CompanyCalendarHttpApi:
  import ApiError.ApiFailure

  /**
   * A closure as the client writes it, flat like the employee hours overrides: `kind` selects which fields are read.
   *   - `period`: `startDate` and `endDate`, both included; `month` and `day` are ignored.
   *   - `annual`: `month` (1-12) and `day` (valid for that month, 29/02 allowed); the dates are ignored.
   */
  final case class ClosureRequest(
      kind: String,
      reason: String,
      startDate: Option[String],
      endDate: Option[String],
      month: Option[Int],
      day: Option[Int],
  ):
    def toDomain(id: UUID): ValidatedNec[String, CompanyClosure] =
      normalizeKind(kind) match
        case "period" =>
          (
            required(startDate, "startDate").andThen(parseDate(_, "startDate")),
            required(endDate, "endDate").andThen(parseDate(_, "endDate")),
          ).mapN((_, _)).andThen { case (first, last) => CompanyClosure.createPeriod(ClosureId(id), first, last, reason) }
        case "annual" =>
          (required(month, "month"), required(day, "day")).mapN((_, _)).andThen { case (closureMonth, closureDay) =>
            CompanyClosure.createAnnual(ClosureId(id), closureMonth, closureDay, reason)
          }
        case other => s"kind '$other' non è un valore ammesso: usa period oppure annual.".invalidNec
  end ClosureRequest

  object ClosureRequest:
    val example: ClosureRequest =
      ClosureRequest("period", "Chiusura estiva", Some("2026-08-10T00:00:00.000Z"), Some("2026-08-21T00:00:00.000Z"), None, None)

  final case class ClosureResponse(
      id: UUID,
      kind: String,
      reason: String,
      startDate: Option[String],
      endDate: Option[String],
      month: Option[Int],
      day: Option[Int],
  )

  object ClosureResponse:
    def fromDomain(closure: CompanyClosure): ClosureResponse = closure match
      case CompanyClosure.Period(id, firstDay, lastDay, reason) =>
        ClosureResponse(id.value, "period", reason, Some(formatDate(firstDay)), Some(formatDate(lastDay)), None, None)
      case CompanyClosure.Annual(id, month, dayOfMonth, reason) =>
        ClosureResponse(id.value, "annual", reason, None, None, Some(month), Some(dayOfMonth))

  private[service] def failure(error: CompanyCalendarError, id: UUID): ApiFailure = error match
    case CompanyCalendarError.ClosureNotFound => ApiError.notFound("La chiusura richiesta non esiste.", List(id.toString))
    case CompanyCalendarError.ClosureAlreadyExists => ApiError.conflict("closure-already-exists", "Esiste già una chiusura con questo id.", Nil)
    case CompanyCalendarError.OverlappingClosures =>
      ApiError.conflict(
        "overlapping-closures",
        "La chiusura si sovrappone a un'altra: due periodi hanno un giorno in comune, oppure due chiusure annuali cadono nello stesso giorno e mese.",
        Nil,
      )

  private def normalizeKind(value: String): String = value.trim.nn.toLowerCase(Locale.ROOT).nn

  given Codec[ClosureRequest] = deriveCodec
  given Codec[ClosureResponse] = deriveCodec
  given Schema[ClosureRequest] = Schema.derived
  given Schema[ClosureResponse] = Schema.derived

  private val collection = "company-calendar" / "closures"

  val create: Secured.SecuredEndpoint[ClosureRequest, ClosureResponse] =
    Secured.base.post
      .in(collection)
      .tag("Company calendar")
      .summary("Add a company closure")
      .in(jsonBody[ClosureRequest].example(ClosureRequest.example))
      .out(jsonBody[ClosureResponse])

  val list: Secured.SecuredEndpoint[Unit, List[ClosureResponse]] =
    Secured.base.get.in(collection).tag("Company calendar").summary("List company closures").out(jsonBody[List[ClosureResponse]])

  val update: Secured.SecuredEndpoint[(UUID, ClosureRequest), ClosureResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id"))
      .tag("Company calendar")
      .summary("Replace a company closure")
      .in(jsonBody[ClosureRequest].example(ClosureRequest.example))
      .out(jsonBody[ClosureResponse])

  val delete: Secured.SecuredEndpoint[UUID, Unit] =
    Secured.base.delete
      .in(collection / path[UUID]("id"))
      .tag("Company calendar")
      .summary("Remove a company closure")
      .out(statusCode(StatusCode.NoContent))

  def endpoints: List[AnyEndpoint] = List(create, list, update, delete)

  def routes(store: CompanyCalendarApp.Store, security: ApiSecurity): List[ServerEndpoint[Any, IO]] = List(
    security.secure(create, Role.Admin)(createLogic(store)),
    security.secure(list, Role.Viewer)(_ => listLogic(store)),
    security.secure(update, Role.Admin)(updateLogic(store)),
    security.secure(delete, Role.Admin)(deleteLogic(store)),
  )

  private def createLogic(store: CompanyCalendarApp.Store)(request: ClosureRequest): IO[Either[ApiFailure, ClosureResponse]] =
    IO.randomUUID.flatMap(id => write(request.toDomain(id), id)(CompanyCalendarApp.add(store, _)))

  // Unexpected failures are answered by the safety net of `ApiSecurity.secure`.

  private def listLogic(store: CompanyCalendarApp.Store): IO[Either[ApiFailure, List[ClosureResponse]]] =
    CompanyCalendarApp.get(store).map(_.closures.map(ClosureResponse.fromDomain).asRight)

  private def updateLogic(store: CompanyCalendarApp.Store)(id: UUID, request: ClosureRequest): IO[Either[ApiFailure, ClosureResponse]] =
    write(request.toDomain(id), id)(CompanyCalendarApp.update(store, _))

  private def deleteLogic(store: CompanyCalendarApp.Store)(id: UUID): IO[Either[ApiFailure, Unit]] =
    CompanyCalendarApp.remove(store, ClosureId(id)).map(_.leftMap(failure(_, id)))

  /** Validates the closure, sends it with `command`, and answers with the stored closure. */
  private def write(closure: ValidatedNec[String, CompanyClosure], id: UUID)(
      command: CompanyClosure => IO[Either[CompanyCalendarError, Unit]],
  ): IO[Either[ApiFailure, ClosureResponse]] =
    closure.toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(valid) =>
        command(valid).map(_.bimap(failure(_, id), _ => ClosureResponse.fromDomain(valid)))
end CompanyCalendarHttpApi
