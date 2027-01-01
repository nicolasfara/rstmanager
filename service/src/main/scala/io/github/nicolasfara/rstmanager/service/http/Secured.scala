package io.github.nicolasfara.rstmanager.service.http

import java.util.UUID

import io.github.nicolasfara.rstmanager.service.auth.{ AuthedUser, JwtValidator, Role }

import cats.effect.IO
import cats.syntax.all.*
import org.typelevel.log4cats.slf4j.Slf4jLogger
import sttp.model.StatusCode
import sttp.model.headers.WWWAuthenticateChallenge
import sttp.tapir.*
import sttp.tapir.server.ServerEndpoint

/** Bearer-secured variant of [[ApiError.base]]: every protected endpoint under `/api/v1` derives from [[Secured.base]]. */
object Secured:
  import ApiError.ApiFailure

  /** An endpoint whose security input is the raw bearer token. */
  type SecuredEndpoint[I, R] = Endpoint[String, I, ApiFailure, R, Any]

  val base: SecuredEndpoint[Unit, Unit] =
    ApiError.base.securityIn(auth.bearer[String](WWWAuthenticateChallenge.bearer).securitySchemeName("bearerAuth"))

  def unauthorized(reason: String): ApiFailure =
    StatusCode.Unauthorized -> ApiError("unauthorized", "Sessione non valida o scaduta: accedi di nuovo.", List(reason))

  def forbidden(required: Role): ApiFailure =
    StatusCode.Forbidden -> ApiError("forbidden", s"Non hai i permessi per questa operazione (serve il ruolo '${required.name}').", Nil)
end Secured

/**
 * Applies token validation and the per-endpoint required role, leaving the business logic untouched.
 *
 * It is also the safety net of every endpoint: an unexpected failure of the logic is logged under a fresh reference id and answered with the
 * documented [[ApiError]] payload (status 500) carrying only that reference, never with the error itself nor the plain-text error of the interpreter.
 * The logic therefore only maps the failures it expects (rejections, missing entities) and lets the unexpected ones raise.
 */
final class ApiSecurity(validator: JwtValidator):
  import ApiError.ApiFailure

  /** Secures `e` behind `required`; an unexpected failure is answered with [[ApiError.internal]]. */
  def secure[I, R](e: Secured.SecuredEndpoint[I, R], required: Role)(logic: I => IO[Either[ApiFailure, R]]): ServerEndpoint[Any, IO] =
    secure(e, required, ApiError.internal)(logic)

  /** Like [[secure]], answering an unexpected failure with `onError` (the warehouse endpoints answer in Italian). */
  def secure[I, R](e: Secured.SecuredEndpoint[I, R], required: Role, onError: UUID => ApiFailure)(
      logic: I => IO[Either[ApiFailure, R]],
  ): ServerEndpoint[Any, IO] =
    e.serverSecurityLogic(token => validator.authorize(token, required))
      .serverLogic((_: AuthedUser) => input => ApiSecurity.guarded(e.showShort, onError)(logic(input)))
end ApiSecurity

object ApiSecurity:
  private val logger = Slf4jLogger.getLogger[IO]

  /** Runs `logic`, logging an unexpected failure (with the endpoint `name` and a fresh reference) and answering it with `onError(reference)`. */
  private[http] def guarded[R](name: String, onError: UUID => ApiError.ApiFailure)(
      logic: IO[Either[ApiError.ApiFailure, R]],
  ): IO[Either[ApiError.ApiFailure, R]] =
    logic.handleErrorWith { error =>
      IO.randomUUID.flatTap(reference => logger.error(error)(s"Unexpected failure of $name (reference $reference).")).map(onError(_).asLeft)
    }
