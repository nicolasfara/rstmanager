package io.github.nicolasfara.rstmanager.service.auth

import java.math.BigInteger
import java.nio.charset.StandardCharsets
import java.security.KeyFactory
import java.security.interfaces.RSAPublicKey
import java.security.spec.RSAPublicKeySpec
import java.util.Base64

import scala.concurrent.duration.FiniteDuration

import cats.effect.{ Clock, IO, Ref }
import cats.effect.std.Mutex
import cats.syntax.all.*
import io.circe.Json
import org.http4s.Uri
import org.http4s.client.Client

/**
 * Fetches and caches the realm RSA signing keys (JWKS) by `kid`.
 *
 * Unknown kids trigger a re-fetch (covering Keycloak key rotation), rate-limited by `minRefetchInterval` so a flood of requests with bogus kids
 * cannot hammer Keycloak.
 */
final class JwksClient private (
    client: Client[IO],
    jwksUri: Uri,
    state: Ref[IO, JwksClient.State],
    refetching: Mutex[IO],
    minRefetchInterval: FiniteDuration,
):
  import JwksClient.State

  def keyFor(kid: String): IO[Option[RSAPublicKey]] =
    state.get.flatMap { current =>
      current.keys.get(kid) match
        case found @ Some(_) => IO.pure(found)
        case None => refetchIfAllowed(kid).map(_.keys.get(kid))
    }

  /** Unconditional fetch; raises on transport/parse errors so the caller can retry at startup. */
  def refresh: IO[Unit] =
    for
      body <- client.expect[String](jwksUri)
      json <- IO.fromEither(io.circe.parser.parse(body))
      keys <- IO.fromEither(JwksClient.parseJwks(json).left.map(new IllegalStateException(_)))
      now <- Clock[IO].realTime
      _ <- state.set(State(keys, now))
    yield ()

  /**
   * Best-effort fetch of the keys, looking for `kid`, keeping the previous keys on failure. Fetches run one at a time and at most once per
   * `minRefetchInterval`, the window starting when a fetch starts: a failing Keycloak is not asked again by every request, and the requests that
   * waited for a running fetch read what it brought (fetching again only if it did not bring `kid` and the window is over).
   */
  private def refetchIfAllowed(kid: String): IO[State] =
    refetching.lock.surround(
      for
        now <- Clock[IO].realTime
        current <- state.get
        _ <-
          if current.keys.contains(kid) || now - current.lastFetch < minRefetchInterval then IO.unit
          else state.update(_.copy(lastFetch = now)) *> refresh.attempt.void
      yield (),
    ) *> state.get
end JwksClient

object JwksClient:
  final case class State(keys: Map[String, RSAPublicKey], lastFetch: FiniteDuration)

  def build(client: Client[IO], jwksUri: Uri, minRefetchInterval: FiniteDuration): IO[JwksClient] =
    (Ref.of[IO, State](State(Map.empty, -minRefetchInterval)), Mutex[IO]).mapN(new JwksClient(client, jwksUri, _, _, minRefetchInterval))

  /** Parses a JWKS document into `kid -> RSAPublicKey`, skipping non-RSA/non-signature/malformed entries. */
  def parseJwks(json: Json): Either[String, Map[String, RSAPublicKey]] =
    json.hcursor.downField("keys").as[List[Json]].left.map(_ => "JWKS document has no 'keys' array.").map { entries =>
      entries.flatMap { entry =>
        val cursor = entry.hcursor
        val usableForSignatures =
          cursor.get[String]("kty").toOption.contains("RSA") && cursor.get[String]("use").toOption.forall(_ == "sig")
        if !usableForSignatures then None
        else
          for
            kid <- cursor.get[String]("kid").toOption
            modulus <- cursor.get[String]("n").toOption
            exponent <- cursor.get[String]("e").toOption
            key <- rsaPublicKey(modulus, exponent).toOption
          yield kid -> key
      }.toMap
    }

  private def rsaPublicKey(modulus: String, exponent: String): Either[Throwable, RSAPublicKey] =
    Either.catchNonFatal {
      val decoder = Base64.getUrlDecoder.nn
      val spec = new RSAPublicKeySpec(new BigInteger(1, decoder.decode(modulus).nn), new BigInteger(1, decoder.decode(exponent).nn))
      KeyFactory.getInstance("RSA").nn.generatePublic(spec).nn
    }.flatMap {
      case key: RSAPublicKey => Right(key)
      case other => Left(new IllegalStateException(s"Unexpected key type: ${other.getClass.getName}"))
    }

  private[auth] def utf8(bytes: Array[Byte]): String = new String(bytes, StandardCharsets.UTF_8)
end JwksClient
