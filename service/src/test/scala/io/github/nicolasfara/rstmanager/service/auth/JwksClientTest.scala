package io.github.nicolasfara.rstmanager.service.auth

import java.security.KeyPairGenerator
import java.security.interfaces.RSAPublicKey
import java.util.Base64

import scala.concurrent.duration.*

import cats.effect.{ IO, Ref }
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import org.http4s.{ HttpApp, Response, Status }
import org.http4s.client.Client
import org.http4s.implicits.*
import org.scalatest.EitherValues
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers

final class JwksClientTest extends AnyFlatSpecLike with Matchers with EitherValues:

  private def rsaJwkEntry(kid: String): (String, RSAPublicKey) =
    val generator = KeyPairGenerator.getInstance("RSA").nn
    generator.initialize(2048)
    val publicKey = generator.generateKeyPair().nn.getPublic match
      case rsa: RSAPublicKey => rsa
      case other => fail(s"Expected an RSA public key, got $other")
    val encoder = Base64.getUrlEncoder.nn.withoutPadding.nn
    val n = encoder.encodeToString(publicKey.getModulus.nn.toByteArray).nn
    val e = encoder.encodeToString(publicKey.getPublicExponent.nn.toByteArray).nn
    val json = s"""{"kty":"RSA","use":"sig","alg":"RS256","kid":"$kid","n":"$n","e":"$e"}"""
    (json, publicKey)

  "JwksClient.parseJwks" should "extract RSA signing keys by kid" in {
    val (entry1, key1) = rsaJwkEntry("kid-1")
    val (entry2, key2) = rsaJwkEntry("kid-2")
    val doc = io.circe.parser.parse(s"""{"keys":[$entry1,$entry2]}""").value

    val keys = JwksClient.parseJwks(doc).value
    keys.keySet shouldBe Set("kid-1", "kid-2")
    keys("kid-1").getModulus.nn shouldBe key1.getModulus.nn
    keys("kid-2").getModulus.nn shouldBe key2.getModulus.nn
  }

  it should "skip non-RSA, encryption-use, and malformed entries" in {
    val (entry, _) = rsaJwkEntry("good")
    val doc = io.circe.parser
      .parse(
        s"""{"keys":[
            $entry,
            {"kty":"EC","use":"sig","kid":"ec-key","crv":"P-256","x":"AA","y":"AA"},
            {"kty":"RSA","use":"enc","kid":"enc-key","n":"AQAB","e":"AQAB"},
            {"kty":"RSA","use":"sig","kid":"broken","n":"%%not-base64%%","e":"AQAB"},
            {"kty":"RSA","use":"sig","n":"AQAB","e":"AQAB"}
          ]}""",
      )
      .value

    JwksClient.parseJwks(doc).value.keySet shouldBe Set("good")
  }

  it should "fail on a document without a keys array" in {
    JwksClient.parseJwks(io.circe.parser.parse("""{"foo":1}""").value).isLeft shouldBe true
  }

  /** A JWKS client over a Keycloak answering `response`, and the number of fetches it served after `requests` ran. */
  private def fetching[A](response: IO[Response[IO]])(requests: JwksClient => IO[A]): (A, Int) =
    (for
      fetches <- Ref.of[IO, Int](0)
      client = Client.fromHttpApp(HttpApp[IO](_ => fetches.update(_ + 1) >> response))
      jwks <- JwksClient.build(client, uri"http://keycloak/realms/rstmanager/protocol/openid-connect/certs", 1.hour)
      result <- requests(jwks)
      count <- fetches.get
    yield (result, count)).unsafeRunSync()

  "JwksClient.keyFor" should "fetch the keys once for concurrent requests of an unknown kid, and not again within the window" in {
    val (entry, key) = rsaJwkEntry("kid-1")
    val ok = IO.pure(Response[IO](Status.Ok).withEntity(s"""{"keys":[$entry]}"""))
    val ((found, unknown), fetches) = fetching(ok)(jwks => (List.fill(10)(jwks.keyFor("kid-1")).parSequence, jwks.keyFor("rotated")).tupled)

    found.flatten.map(_.getModulus.nn) shouldBe List.fill(10)(key.getModulus.nn)
    unknown shouldBe None
    fetches shouldBe 1
  }

  it should "ask a failing Keycloak once per window, however many requests wait for it" in {
    val (found, fetches) = fetching(IO.pure(Response[IO](Status.InternalServerError)))(jwks => List.fill(10)(jwks.keyFor("kid-1")).parSequence)

    found.flatten shouldBe empty
    fetches shouldBe 1
  }
end JwksClientTest
