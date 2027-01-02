package io.github.nicolasfara.rstmanager.customer.service

import java.util.{ Locale, UUID }

import io.github.nicolasfara.rstmanager.api.CustomerDtos
import io.github.nicolasfara.rstmanager.api.list.{ CustomerList, Page }
import io.github.nicolasfara.rstmanager.customer.domain.*
import io.github.nicolasfara.rstmanager.service.auth.Role
import io.github.nicolasfara.rstmanager.service.http.{ ApiError, ApiSecurity, ListParams, Secured }
import io.github.nicolasfara.rstmanager.service.http.ListParams.given

import cats.data.{ NonEmptyChain, ValidatedNec }
import cats.effect.IO
import cats.syntax.all.*
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.json.circe.*
import sttp.tapir.server.ServerEndpoint

/** JSON DTOs, tapir endpoints, and http4s server logic for the customer CRUD API. */
object CustomerHttpApi:
  export io.github.nicolasfara.rstmanager.api.CustomerDtos.{ CustomerRequest, CustomerResponse }

  import ApiError.ApiFailure

  given customerRequestOps: AnyRef with
    extension (dto: CustomerRequest)
      def toDomain(id: UUID): ValidatedNec[String, Customer] =
        import dto.*
        customerTypeToDomain(customerType).andThen { parsedType =>
          Customer.createCustomer(
            CustomerId(id),
            name,
            surname,
            email,
            phone,
            street,
            city,
            postalCode,
            country,
            fiscalCode,
            parsedType,
            businessName,
            pec,
            notes,
            boatModel,
            boatName,
            boatBerth,
            port,
          )
        }
    end extension
  end customerRequestOps

  given customerRequestCompanionOps: AnyRef with
    extension (companion: CustomerDtos.CustomerRequest.type)
      def example: CustomerRequest =
        CustomerRequest(
          "Giulia",
          "Bianchi",
          Some("giulia.bianchi@example.com"),
          Some("+393331234567"),
          Some("Via Roma 10"),
          Some("Bologna"),
          Some("40121"),
          Some("IT"),
          Some("RSSMRA85M01H501Z"),
          "individual",
          None,
          Some("giulia.bianchi@pec.example.com"),
          Some("Cliente storico"),
          Some("Sun Odyssey 410"),
          Some("Aurora"),
          Some("B12"),
          Some("Marina di Rimini"),
        )
    end extension
  end customerRequestCompanionOps

  given customerResponseCompanionOps: AnyRef with
    extension (companion: CustomerDtos.CustomerResponse.type)
      def fromDomain(customer: Customer): CustomerResponse =
        CustomerResponse(
          customer.id.value,
          customer.contactInfo.name,
          customer.contactInfo.surname,
          customer.contactInfo.email,
          customer.contactInfo.phone,
          customer.address.street,
          customer.address.city,
          customer.address.postalCode,
          customer.address.country,
          customer.fiscalCode,
          customer.customerType.toString.toLowerCase(Locale.ROOT).nn,
          customer.businessName,
          customer.pec,
          customer.notes,
          customer.boat.model,
          customer.boat.name,
          customer.boat.berth,
          customer.boat.port,
        )
    end extension
  end customerResponseCompanionOps

  private def customerTypeToDomain(value: String): ValidatedNec[String, CustomerType] =
    val normalized: String = value.trim.nn.toLowerCase(Locale.ROOT).nn
    normalized match
      case "individual" => CustomerType.Individual.validNec
      case "company" => CustomerType.Company.validNec
      case other => s"customerType '$other' non è un valore ammesso: usa individual oppure company.".invalidNec

  /** The answer to a rejected command on customer `id`. */
  private[service] def failure(error: CustomerError, id: UUID): ApiFailure = error match
    case CustomerError.CustomerAlreadyExists => ApiError.conflict("customer-already-exists", "Esiste già un cliente con questo id.", Nil)
    case CustomerError.CustomerNotFound => ApiError.notFound("Il cliente richiesto non esiste.", List(id.toString))
    case CustomerError.TaxCodeDoesNotMatchCustomerType(customerType) =>
      ApiError.validation(NonEmptyChain.one(customerType match
        case CustomerType.Individual => "Un cliente privato deve avere un codice fiscale italiano valido"
        case CustomerType.Company => "Un cliente azienda deve avere una partita IVA valida di 11 cifre"))
    case CustomerError.CustomerIdMismatch =>
      ApiError.conflict("customer-id-mismatch", "L'id del cliente non corrisponde al cliente indicato nel percorso.", Nil)

  given Schema[CustomerRequest] = Schema.derived
  given Schema[CustomerResponse] = Schema.derived

  private val collection = "customers"

  val create: Secured.SecuredEndpoint[CustomerRequest, CustomerResponse] =
    Secured.base.post
      .in(collection)
      .tag("Customers")
      .summary("Create a customer")
      .in(jsonBody[CustomerRequest].example(CustomerRequest.example))
      .out(jsonBody[CustomerResponse])

  val list: Secured.SecuredEndpoint[ListParams, Page[CustomerResponse]] =
    Secured.base.get
      .in(collection)
      .in(ListParams.input(CustomerList.Columns.all))
      .tag("Customers")
      .summary("List the customers: search, sort and page them, by name unless sorted")
      .out(jsonBody[Page[CustomerResponse]])

  val read: Secured.SecuredEndpoint[UUID, CustomerResponse] =
    Secured.base.get.in(collection / path[UUID]("id")).tag("Customers").summary("Read a customer").out(jsonBody[CustomerResponse])

  val update: Secured.SecuredEndpoint[(UUID, CustomerRequest), CustomerResponse] =
    Secured.base.put
      .in(collection / path[UUID]("id"))
      .tag("Customers")
      .summary("Replace a customer")
      .in(jsonBody[CustomerRequest].example(CustomerRequest.example))
      .out(jsonBody[CustomerResponse])

  val delete: Secured.SecuredEndpoint[UUID, Unit] =
    Secured.base.delete.in(collection / path[UUID]("id")).tag("Customers").summary("Delete a customer").out(statusCode(StatusCode.NoContent))

  def endpoints: List[AnyEndpoint] = List(create, list, read, update, delete)

  def routes(store: CustomerApp.Store, security: ApiSecurity): List[ServerEndpoint[Any, IO]] = List(
    security.secure(create, Role.Admin)(createLogic(store)),
    security.secure(list, Role.Viewer)(listLogic(store)),
    security.secure(read, Role.Viewer)(readLogic(store)),
    security.secure(update, Role.Admin)(updateLogic(store)),
    security.secure(delete, Role.Admin)(deleteLogic(store)),
  )

  // Unexpected failures are answered by the safety net of `ApiSecurity.secure`.

  private def createLogic(store: CustomerApp.Store)(request: CustomerRequest): IO[Either[ApiFailure, CustomerResponse]] =
    IO.randomUUID.flatMap { id =>
      request.toDomain(id).toEither match
        case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
        case Right(customer) => CustomerApp.create(store, customer).map(_.bimap(failure(_, id), _ => CustomerResponse.fromDomain(customer)))
    }

  private[rstmanager] def listLogic(store: CustomerApp.Store)(params: ListParams): IO[Either[ApiFailure, Page[CustomerResponse]]] =
    params.toQuery(CustomerList.Columns.all).toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(query) => CustomerApp.list(store).map(found => CustomerList.page(found.map(CustomerResponse.fromDomain), query).asRight)

  private def readLogic(store: CustomerApp.Store)(id: UUID): IO[Either[ApiFailure, CustomerResponse]] =
    CustomerApp
      .get(store, CustomerId(id))
      .map(_.map(CustomerResponse.fromDomain).toRight(ApiError.notFound("Il cliente richiesto non esiste.", List(id.toString))))

  private def updateLogic(store: CustomerApp.Store)(id: UUID, request: CustomerRequest): IO[Either[ApiFailure, CustomerResponse]] =
    request.toDomain(id).toEither match
      case Left(errors) => IO.pure(ApiError.validation(errors).asLeft)
      case Right(customer) => CustomerApp.update(store, customer).map(_.bimap(failure(_, id), _ => CustomerResponse.fromDomain(customer)))

  private def deleteLogic(store: CustomerApp.Store)(id: UUID): IO[Either[ApiFailure, Unit]] =
    CustomerApp.delete(store, CustomerId(id)).map(_.leftMap(failure(_, id)))
end CustomerHttpApi
