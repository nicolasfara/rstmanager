package io.github.nicolasfara.rstmanager.service.http

import java.security.{ KeyPair, KeyPairGenerator }
import java.security.interfaces.RSAPublicKey
import java.time.Instant
import java.util.UUID

import io.github.nicolasfara.rstmanager.service.auth.{ AuthConfig, JwtValidator, Role }

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import org.http4s.{ AuthScheme, Credentials, Method, Request, Status }
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*
import pdi.jwt.{ JwtAlgorithm, JwtCirce, JwtClaim, JwtHeader }
import sttp.model.StatusCode
import sttp.tapir.*
import sttp.tapir.json.circe.*
import sttp.tapir.server.http4s.Http4sServerInterpreter

class ApiSecurityTest extends AnyFlatSpecLike:
  private val issuer = "http://localhost:3333/auth/realms/rstmanager"
  private val clientId = "rstmanager-frontend"
  private val kid = "test-kid"
  private val boom = new RuntimeException("boom")

  private val keyPair: KeyPair =
    val generator = KeyPairGenerator.getInstance("RSA").nn
    generator.initialize(2048)
    generator.generateKeyPair().nn

  private val security = ApiSecurity(
    JwtValidator(key => IO.pure(Option.when(key == kid)(keyPair.getPublic).collect { case rsa: RSAPublicKey => rsa }), AuthConfig(issuer, clientId)),
  )

  private val token: String =
    val now = Instant.now.nn.getEpochSecond
    val claim = JwtClaim(
      content = s"""{"azp":"$clientId","realm_access":{"roles":["viewer"]}}""",
      issuer = Some(issuer),
      subject = Some("subject-1"),
      expiration = Some(now + 300),
      issuedAt = Some(now),
    )
    JwtCirce.encode(JwtHeader(Some(JwtAlgorithm.RS256), Some("JWT"), None, Some(kid)), claim, keyPair.getPrivate.nn)

  private val failing: Secured.SecuredEndpoint[Unit, String] = Secured.base.get.in("failing").out(jsonBody[String])

  /** Calls `GET /api/v1/failing`, served by `endpoint`, with a valid viewer token: its status and body. */
  private def call(endpoint: sttp.tapir.server.ServerEndpoint[Any, IO]): (Status, String) =
    val request = Request[IO](Method.GET, uri"/api/v1/failing").putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, token)))
    Http4sServerInterpreter[IO]()
      .toRoutes(endpoint)
      .orNotFound
      .run(request)
      .flatMap(response => response.as[String].map(response.status -> _))
      .unsafeRunSync()

  "ApiSecurity.guarded" should "answer an unexpected failure of the logic with onError, under a fresh reference" in:
    val answer = ApiSecurity.guarded[Int]("GET /failing", ApiError.internal)(IO.raiseError(boom)).unsafeRunSync()

    answer match
      case Left((status, error)) =>
        status shouldEqual StatusCode.InternalServerError
        error.code shouldEqual "internal-error"
        error.details should have size 1
        error.details.headOption.getOrElse("") should startWith("Riferimento: ")
      case other => fail(s"Expected a failure, got: $other")

  it should "never send the error itself to the client" in:
    val answer = ApiSecurity.guarded[Int]("GET /failing", ApiError.internal)(IO.raiseError(boom)).unsafeRunSync()

    answer.left.toOption.map((_, error) => (error.message :: error.details).exists(_.contains("boom"))) shouldEqual Some(false)

  it should "leave the answers of the logic as they are" in:
    val missing = ApiError.notFound("L'ordine richiesto non esiste.", List("1"))

    ApiSecurity.guarded[Int]("GET /failing", ApiError.internal)(IO.pure(Right(1))).unsafeRunSync() shouldEqual Right(1)
    ApiSecurity.guarded[Int]("GET /failing", ApiError.internal)(IO.pure(Left(missing))).unsafeRunSync() shouldEqual Left(missing)

  "ApiSecurity.secure" should "answer an unexpected failure with status 500 and the ApiError payload" in:
    val (status, body) = call(security.secure(failing, Role.Viewer)(_ => IO.raiseError(boom)))

    status shouldEqual Status.InternalServerError
    io.circe.parser.decode[ApiError](body).map(error => (error.code, error.details.exists(_.contains("boom")))) shouldEqual Right(
      ("internal-error", false),
    )

  it should "answer an unexpected failure with the given onError" in:
    val onError = (_: UUID) => StatusCode.InternalServerError -> ApiError("errore-interno", "Errore inatteso.", Nil)
    val (status, body) = call(security.secure(failing, Role.Viewer, onError)(_ => IO.raiseError(boom)))

    status shouldEqual Status.InternalServerError
    io.circe.parser.decode[ApiError](body) shouldEqual Right(ApiError("errore-interno", "Errore inatteso.", Nil))

  it should "still check the role before running the logic" in:
    call(security.secure(failing, Role.Admin)(_ => IO.raiseError(boom)))._1 shouldEqual Status.Forbidden
end ApiSecurityTest
