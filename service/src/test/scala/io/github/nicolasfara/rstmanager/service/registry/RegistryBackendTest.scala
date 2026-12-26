package io.github.nicolasfara.rstmanager.service.registry

import cats.effect.{ IO, Ref }
import cats.effect.unsafe.implicits.global
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class RegistryBackendTest extends AnyFlatSpecLike:
  /** Runs `createListed` with a registry recording its operations, `registers` telling whether the id was new. */
  private def run(registers: Boolean)(create: Ref[IO, List[String]] => IO[Either[String, Unit]]): (Either[String, Unit], List[String]) =
    (for
      log <- Ref.of[IO, List[String]](Nil)
      result <- RegistryBackend
        .createListed(log.update(_ :+ "register").as(registers), log.update(_ :+ "deregister"))(create(log))
        .attempt
      entries <- log.get
    yield (result.fold(error => Left(s"raised ${error.getMessage}"), identity), entries)).unsafeRunSync()

  "RegistryBackend.createListed" should "register the id before creating the entity" in:
    run(registers = true)(log => log.update(_ :+ "create").as(Right(()))) shouldEqual ((Right(()), List("register", "create")))

  it should "deregister the id it registered when the creation is rejected" in:
    run(registers = true)(_ => IO.pure(Left("rejected"))) shouldEqual ((Left("rejected"), List("register", "deregister")))

  it should "keep an id that was already registered when the creation is rejected" in:
    run(registers = false)(_ => IO.pure(Left("already exists"))) shouldEqual ((Left("already exists"), List("register")))

  it should "keep the id when the creation fails with an error, as the entity may have been written" in:
    run(registers = true)(_ => IO.raiseError(new RuntimeException("timeout"))) shouldEqual ((Left("raised timeout"), List("register")))

  it should "not create the entity when the registration fails" in:
    val created = Ref.of[IO, Boolean](false).unsafeRunSync()
    val result = RegistryBackend
      .createListed[String](IO.raiseError(new RuntimeException("db down")), IO.unit)(created.set(true).as(Right(())))
      .attempt
      .unsafeRunSync()

    result.isLeft shouldBe true
    created.get.unsafeRunSync() shouldBe false
end RegistryBackendTest
