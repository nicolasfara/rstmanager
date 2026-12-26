package io.github.nicolasfara.rstmanager.service.http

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
    StatusCode.Unauthorized -> ApiError("unauthorized", "A valid bearer token is required.", List(reason))

  def forbidden(required: Role): ApiFailure =
    StatusCode.Forbidden -> ApiError("forbidden", s"This operation requires the '${required.name}' role.", Nil)
end Secured

/**
 * Applies token validation and the per-endpoint required role, leaving the business logic untouched.
 *
 * It is also the safety net of every endpoint: an unexpected failure of the logic is logged and answered with the documented [[ApiError]] payload
 * (status 500), never with the plain-text error of the interpreter. The logic therefore only maps the failures it expects (rejections, missing
 * entities) and lets the unexpected ones raise.
 */
final class ApiSecurity(validator: JwtValidator):
  import ApiError.ApiFailure

  /** Secures `e` behind `required`; an unexpected failure is answered with [[ApiError.internal]]. */
  def secure[I, R](e: Secured.SecuredEndpoint[I, R], required: Role)(logic: I => IO[Either[ApiFailure, R]]): ServerEndpoint[Any, IO] =
    secure(e, required, ApiError.internal)(logic)

  /** Like [[secure]], answering an unexpected failure with `onError` (the warehouse endpoints answer in Italian). */
  def secure[I, R](e: Secured.SecuredEndpoint[I, R], required: Role, onError: Throwable => ApiFailure)(
      logic: I => IO[Either[ApiFailure, R]],
  ): ServerEndpoint[Any, IO] =
    e.serverSecurityLogic(token => validator.authorize(token, required))
      .serverLogic((_: AuthedUser) => input => ApiSecurity.guarded(e.showShort, onError)(logic(input)))
end ApiSecurity

object ApiSecurity:
  private val logger = Slf4jLogger.getLogger[IO]

  /** Runs `logic`, logging an unexpected failure (with the endpoint `name`) and answering it with `onError`. */
  private[http] def guarded[R](name: String, onError: Throwable => ApiError.ApiFailure)(
      logic: IO[Either[ApiError.ApiFailure, R]],
  ): IO[Either[ApiError.ApiFailure, R]] =
    logic.handleErrorWith(error => logger.error(error)(s"Unexpected failure of $name.").as(onError(error).asLeft))
