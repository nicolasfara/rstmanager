package io.github.nicolasfara.rstmanager.warehouse.service

import java.util.{ Locale, UUID }

import io.github.nicolasfara.rstmanager.api.WarehouseDtos
import io.github.nicolasfara.rstmanager.api.list.{ Page, SupplierList }
import io.github.nicolasfara.rstmanager.service.auth.Role
import io.github.nicolasfara.rstmanager.service.http.{ ApiError, ApiSecurity, ListParams, Secured }
import io.github.nicolasfara.rstmanager.service.http.ListParams.given
import io.github.nicolasfara.rstmanager.warehouse.domain.supplier.*

import cats.data.ValidatedNec
import cats.effect.IO
import cats.syntax.all.*
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.json.circe.*
import sttp.tapir.server.ServerEndpoint

/** JSON DTOs, tapir endpoints, and http4s server logic for the supplier CRUD API under `/warehouse/suppliers`. Error messages are in Italian. */
object SupplierHttpApi:
  export io.github.nicolasfara.rstmanager.api.WarehouseDtos.{ SupplierRequest, SupplierResponse }

  import ApiError.ApiFailure
  import WarehouseHttpSupport.{ conflict, internal, notFound, validation }

  given supplierRequestOps: AnyRef with
    extension (dto: SupplierRequest)
      def toDomain(id: UUID): ValidatedNec[String, Supplier] =
        import dto.*
        Supplier.createSupplier(SupplierId(id), name, vatNumber, email, phone, address, notes)

  given supplierRequestCompanionOps: AnyRef with
    extension (companion: WarehouseDtos.SupplierRequest.type)
      def example: SupplierRequest =
        SupplierRequest(
          "Tessuti Nautici Srl",
          Some("IT01234567890"),
          Some("ordini@tessutinautici.it"),
          Some("+39 0541 123456"),
          Some("Via del Porto 3, 47921 Rimini"),
          Some("Consegna in 5 giorni lavorativi"),
        )

  given supplierResponseCompanionOps: AnyRef with
    extension (companion: WarehouseDtos.SupplierResponse.type)
      def fromDomain(supplier: Supplier): SupplierResponse =
        SupplierResponse(
          supplier.id.value,
          supplier.name,
          supplier.vatNumber,
          supplier.email.map(email => email: String),
          supplier.phone,
          supplier.address,
          supplier.notes,
        )

  private def supplierNotFound(id: UUID): ApiFailure = notFound("Il fornitore richiesto non esiste.", List(id.toString))

  private[service] def failure(error: SupplierError, id: UUID): ApiFailure = error match
    case SupplierError.SupplierAlreadyExists => conflict("supplier-already-exists", "Esiste già un fornitore con questo id.", Nil)
    case SupplierError.SupplierNotFound => supplierNotFound(id)
    case SupplierError.SupplierIdMismatch =>
      conflict("supplier-id-mismatch", "L'id del fornitore non corrisponde al fornitore indicato nel percorso.", Nil)

  given Schema[SupplierRequest] = Schema.derived
  given Schema[SupplierResponse] = Schema.derived

  private val collection = "warehouse" / "suppliers"

  val create: Secured.SecuredEndpoint[SupplierRequest, SupplierResponse] =
    Secured.base.post
      .in(collection)
      .tag("Warehouse")
      .summary("Create a supplier")
      .in(jsonBody[SupplierRequest].example(SupplierRequest.example))
      .out(jsonBody[SupplierResponse])

  val list: Secured.SecuredEndpoint[Unit, List[SupplierResponse]] =
    Secured.base.get.in(collection).tag("Warehouse").summary("List the active suppliers").out(jsonBody[List[SupplierResponse]])

  val page: Secured.SecuredEndpoint[ListParams, Page[SupplierResponse]] =
    Secured.base.get
      .in(collection / "page")
      .in(ListParams.input(SupplierList.Columns.all))
      .tag("Warehouse")
      .summary("Search, sort and page the active suppliers, by name unless sorted")
      .out(jsonBody[Page[SupplierResponse]])

  val read: Secured.SecuredEndpoint[UUID, SupplierResponse] =
    Secured.base.get.in(collection / path[UUID]("id")).tag("Warehouse").summary("Read an active supplier").out(jsonBody[SupplierResponse])

  val update: Secured.SecuredEndpoint[(UUID, SupplierRequest), SupplierResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id"))
      .tag("Warehouse")
      .summary("Replace a supplier")
      .in(jsonBody[SupplierRequest].example(SupplierRequest.example))
      .out(jsonBody[SupplierResponse])

  val delete: Secured.SecuredEndpoint[UUID, Unit] =
    Secured.base.delete
      .in(collection / path[UUID]("id"))
      .tag("Warehouse")
      .summary("Delete a supplier no material references")
      .out(statusCode(StatusCode.NoContent))

  def endpoints: List[AnyEndpoint] = List(create, list, page, read, update, delete)

  def routes(store: SupplierApp.Store, materials: MaterialApp.Store, security: ApiSecurity): List[ServerEndpoint[Any, IO]] = List(
    security.secure(create, Role.Admin, internal)(createLogic(store)),
    security.secure(list, Role.Viewer, internal)(_ => listLogic(store)),
    // Before `read`, whose `{id}` segment would otherwise be tried on "page".
    security.secure(page, Role.Viewer, internal)(pageLogic(store)),
    security.secure(read, Role.Viewer, internal)(readLogic(store)),
    security.secure(update, Role.Admin, internal)(updateLogic(store)),
    security.secure(delete, Role.Admin, internal)(deleteLogic(store, materials)),
  )

  // Unexpected failures are answered by the safety net of `ApiSecurity.secure` (with `internal`).

  private def createLogic(store: SupplierApp.Store)(request: SupplierRequest): IO[Either[ApiFailure, SupplierResponse]] =
    IO.randomUUID.flatMap { id =>
      request.toDomain(id).toEither match
        case Left(errors) => IO.pure(validation(errors).asLeft)
        case Right(supplier) => SupplierApp.create(store, supplier).map(_.bimap(failure(_, id), _ => SupplierResponse.fromDomain(supplier)))
    }

  private def listLogic(store: SupplierApp.Store): IO[Either[ApiFailure, List[SupplierResponse]]] =
    SupplierApp.list(store).map(_.sortBy(supplier => (supplier.name: String).toLowerCase(Locale.ROOT).nn).map(SupplierResponse.fromDomain).asRight)

  private[rstmanager] def pageLogic(store: SupplierApp.Store)(params: ListParams): IO[Either[ApiFailure, Page[SupplierResponse]]] =
    params.toQuery(SupplierList.Columns.all).toEither match
      case Left(errors) => IO.pure(validation(errors).asLeft)
      case Right(query) => SupplierApp.list(store).map(found => SupplierList.page(found.map(SupplierResponse.fromDomain), query).asRight)

  private def readLogic(store: SupplierApp.Store)(id: UUID): IO[Either[ApiFailure, SupplierResponse]] =
    SupplierApp.get(store, SupplierId(id)).map(_.map(SupplierResponse.fromDomain).toRight(supplierNotFound(id)))

  private def updateLogic(store: SupplierApp.Store)(id: UUID, request: SupplierRequest): IO[Either[ApiFailure, SupplierResponse]] =
    request.toDomain(id).toEither match
      case Left(errors) => IO.pure(validation(errors).asLeft)
      case Right(supplier) => SupplierApp.update(store, supplier).map(_.bimap(failure(_, id), _ => SupplierResponse.fromDomain(supplier)))

  /** A supplier referenced by any material, archived ones included, cannot be deleted: the material would lose the supplier of its MPNs. */
  private def deleteLogic(store: SupplierApp.Store, materials: MaterialApp.Store)(id: UUID): IO[Either[ApiFailure, Unit]] =
    MaterialApp.referencingSupplier(materials, SupplierId(id)).flatMap {
      case usedBy if usedBy.nonEmpty =>
        val details = usedBy.map(material => s"${material.info.internalCode} - ${material.info.description}").sorted
        IO.pure(conflict("supplier-in-use", "Il fornitore è usato da uno o più materiali di magazzino.", details).asLeft)
      case _ => SupplierApp.delete(store, SupplierId(id)).map(_.leftMap(failure(_, id)))
    }
end SupplierHttpApi
