package io.github.nicolasfara.rstmanager.service.http

import java.util.UUID

import cats.data.NonEmptyChain
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.json.circe.*

/**
 * Uniform error payload returned by every REST endpoint. `code` is the stable, machine-readable kebab-case identifier; `message` and `details` are
 * shown to the user as they are, so they are in Italian and never carry internal details (exception text, stack traces).
 */
final case class ApiError(code: String, message: String, details: List[String])

object ApiError:
  /** A status code paired with the error body sent to the client. */
  type ApiFailure = (StatusCode, ApiError)

  given Codec[ApiError] = deriveCodec
  given Schema[ApiError] = Schema.derived

  /** Shared base endpoint under `/api/v1` returning [[ApiError]] on failure. */
  val base: PublicEndpoint[Unit, ApiFailure, Unit, Any] =
    endpoint.in("api" / "v1").errorOut(statusCode.and(jsonBody[ApiError]))

  /** A request whose content is not valid, listing every problem. */
  def validation(errors: NonEmptyChain[String]): ApiFailure =
    StatusCode.UnprocessableEntity -> ApiError("invalid-request", "La richiesta non è valida.", errors.toChain.toList)

  /** A missing resource: `message` says what is missing (e.g. "Il cliente richiesto non esiste."), `details` lists the ids. */
  def notFound(message: String, details: List[String]): ApiFailure =
    StatusCode.NotFound -> ApiError("not-found", message, details)

  def conflict(code: String, message: String, details: List[String]): ApiFailure =
    StatusCode.Conflict -> ApiError(code, message, details)

  /**
   * An unexpected failure, answered without any detail of the error: `reference` is the id the server logged the failure under (see [[ApiSecurity]]),
   * so that a user can report it and the logs can be searched for it.
   */
  def internal(reference: UUID): ApiFailure = internal("Errore imprevisto del servizio.", reference)

  /** Like the one-argument `internal`, with the given `message` (e.g. naming the service that failed). */
  def internal(message: String, reference: UUID): ApiFailure =
    StatusCode.InternalServerError -> ApiError(
      "internal-error",
      s"$message Riprova; se il problema persiste, comunica il riferimento.",
      List(s"Riferimento: $reference"),
    )
end ApiError
