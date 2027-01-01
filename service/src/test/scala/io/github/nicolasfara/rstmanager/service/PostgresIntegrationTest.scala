package io.github.nicolasfara.rstmanager.service

import java.util.UUID

import io.github.nicolasfara.rstmanager.TestIds
import io.github.nicolasfara.rstmanager.customer.service.CustomerApp
import io.github.nicolasfara.rstmanager.customer.service.CustomerHttpApi.{ CustomerRequest, given }
import io.github.nicolasfara.rstmanager.service.http.ListParams
import io.github.nicolasfara.rstmanager.service.journalcheck.JournalCheck
import io.github.nicolasfara.rstmanager.service.outbox.OutboxRelay
import io.github.nicolasfara.rstmanager.service.registry.{ EntityCommands, RegistryBackend }
import io.github.nicolasfara.rstmanager.warehouse.domain.supplier.{ Supplier, SupplierError, SupplierId, SupplierService }
import io.github.nicolasfara.rstmanager.warehouse.service.{ MaterialApp, SupplierApp }
import io.github.nicolasfara.rstmanager.warehouse.service.SupplierApp.StoredSupplier
import io.github.nicolasfara.rstmanager.work.service.{ OrderApp, OrderHttpApi }
import io.github.nicolasfara.rstmanager.work.service.OrderDtos.{ *, given }

import cats.effect.{ IO, Ref, Resource }
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import io.github.iltotore.iron.*
import org.scalatest.BeforeAndAfterAll
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*
import org.testcontainers.DockerClientFactory
import org.testcontainers.postgresql.PostgreSQLContainer
import org.typelevel.otel4s.metrics.Meter.Implicits.noop
import org.typelevel.otel4s.trace.Tracer.Implicits.noop
import skunk.Session
import skunk.codec.all.int8
import skunk.implicits.*

/**
 * The persistence layer against a real Postgres (the image of `docker-compose.yml`, started by Testcontainers): the tables edomata's `SkunkDriver`
 * creates, the journal SQL of `StreamReader`, the registry, the outbox and the pre-deploy `JournalCheck`. The other suites use in-memory fakes, which
 * cannot catch a query that Postgres rejects or a journal that does not replay.
 *
 * It runs on the Supplier slice, the reference one. Each test gets a database of its own, so the tests do not see each other's rows. Without Docker
 * the suite is cancelled, except on CI (`CI` set), where a missing Docker is a failure.
 */
class PostgresIntegrationTest extends AnyFlatSpecLike with BeforeAndAfterAll:
  private val user = "rstmanager"
  private val password = "rstmanager"

  private lazy val container: PostgreSQLContainer =
    val postgres = PostgreSQLContainer("postgres:19").withUsername(user).nn.withPassword(password).nn
    postgres.start()
    postgres

  private lazy val databases: Ref[IO, Int] = Ref.unsafe(0)

  override def afterAll(): Unit =
    if DockerClientFactory.instance().nn.isDockerAvailable() then container.stop()

  private def sessions(database: String): Resource[IO, Resource[IO, Session[IO]]] =
    Session
      .Builder[IO]
      .withHost(container.getHost.nn)
      .withPort(container.getFirstMappedPort.nn.intValue)
      .withDatabase(database)
      .withUserAndPassword(user, password)
      .pooled(4)

  /** A pool on a new, empty database. */
  private def freshDatabase: Resource[IO, Resource[IO, Session[IO]]] =
    for
      index <- Resource.eval(databases.updateAndGet(_ + 1))
      name = s"it_$index"
      _ <- sessions("postgres").evalMap(_.use(_.execute(sql"create database #$name".command)))
      pool <- sessions(name)
    yield pool

  /** Runs `test` on a new database, once Docker is known to be there. */
  private def withDatabase[A](test: Resource[IO, Session[IO]] => IO[A]): A =
    val docker = DockerClientFactory.instance().nn.isDockerAvailable()
    if !docker && sys.env.contains("CI") then fail("Docker is not available on CI: the Postgres integration tests cannot run.")
    assume(docker, "Docker is not available: the Postgres integration tests are skipped.")
    freshDatabase.use(test).unsafeRunSync()

  private def supplier(id: Int, name: String): Supplier =
    Supplier
      .createSupplier(
        SupplierId(UUID.fromString(f"00000000-0000-0000-0000-$id%012d").nn),
        name,
        Some("IT01234567890"),
        Some("ordini@tessutinautici.it"),
        Some("+39 0541 123456"),
        Some("Via del Porto 3, Rimini"),
        None,
      )
      .fold(errors => fail(errors.toChain.toList.mkString(", ")), identity)

  private val tessuti = supplier(1, "Tessuti Nautici Srl")
  private val ferramenta = supplier(2, "Ferramenta del Porto")

  private def journalRows(session: Session[IO]): IO[Long] =
    session.unique(sql"""select count(*) from "suppliers".journal""".query(int8))

  "SupplierApp on Postgres" should "create, read, list, update and soft-delete a supplier" in withDatabase { pool =>
    SupplierApp.build(pool).use { store =>
      val renamed = supplier(1, "Tessuti Nautici Rimini Srl")
      for
        created <- SupplierApp.create(store, tessuti)
        _ <- SupplierApp.create(store, ferramenta)
        read <- SupplierApp.get(store, tessuti.id)
        listed <- SupplierApp.list(store)
        updated <- SupplierApp.update(store, renamed)
        afterUpdate <- SupplierApp.get(store, tessuti.id)
        deleted <- SupplierApp.delete(store, tessuti.id)
        afterDelete <- SupplierApp.get(store, tessuti.id)
        stored <- SupplierApp.getAny(store, tessuti.id)
        listedAfterDelete <- SupplierApp.list(store)
      yield
        created shouldEqual Right(())
        read shouldEqual Some(tessuti)
        listed should contain theSameElementsAs List(tessuti, ferramenta)
        updated shouldEqual Right(())
        afterUpdate shouldEqual Some(renamed)
        deleted shouldEqual Right(())
        afterDelete shouldEqual None
        stored shouldEqual Some(StoredSupplier(renamed, deleted = true))
        listedAfterDelete shouldEqual List(ferramenta)
      end for
    }
  }

  it should "reject a second creation of the same supplier and keep it listed once" in withDatabase { pool =>
    SupplierApp.build(pool).use { store =>
      for
        _ <- SupplierApp.create(store, tessuti)
        again <- SupplierApp.create(store, supplier(1, "Un altro nome"))
        listed <- SupplierApp.list(store)
        ids <- RegistryBackend.ids(store.registry)
      yield
        again shouldEqual Left(SupplierError.SupplierAlreadyExists)
        listed shouldEqual List(tessuti)
        ids.toList shouldEqual List(tessuti.id.value)
    }
  }

  it should "read the same state back from the journal after a restart" in withDatabase { pool =>
    val renamed = supplier(2, "Ferramenta del Porto di Rimini")
    val before = SupplierApp.build(pool).use { store =>
      SupplierApp.create(store, tessuti) >> SupplierApp.create(store, ferramenta) >> SupplierApp.update(store, renamed) >>
        SupplierApp.delete(store, tessuti.id)
    }
    // A new store starts with empty snapshots and caches: everything it returns is replayed from the rows written by the first one.
    val after = SupplierApp.build(pool).use { store =>
      (SupplierApp.getAny(store, tessuti.id), SupplierApp.getAny(store, ferramenta.id), SupplierApp.list(store)).tupled
    }
    (before >> after).map { (deletedOne, activeOne, listed) =>
      deletedOne shouldEqual Some(StoredSupplier(tessuti, deleted = true))
      activeOne shouldEqual Some(StoredSupplier(renamed, deleted = false))
      listed shouldEqual List(renamed)
    }
  }

  it should "handle a command resent under the same command id once" in withDatabase { pool =>
    SupplierApp.build(pool).use { store =>
      val create = EntityCommands.dispatchAs(store.service, tessuti.id.toString, SupplierService.Command.Create(tessuti), "create-tessuti")
      for
        first <- create
        second <- create
        rows <- pool.use(journalRows)
      yield
        first shouldEqual Right(())
        second shouldEqual Right(())
        rows shouldEqual 1L
    }
  }

  it should "relay each notification of the outbox once" in withDatabase { pool =>
    SupplierApp.build(pool).use { store =>
      for
        relayed <- Ref[IO].of(List.empty[SupplierService.Notification])
        record = OutboxRelay.drain(store.entity.outbox)(items => relayed.update(_ ++ items.toList.map(_.data)))
        _ <- SupplierApp.create(store, tessuti) >> SupplierApp.update(store, supplier(1, "Tessuti Nautici Rimini Srl"))
        _ <- record
        _ <- record
        notifications <- relayed.get
      yield notifications shouldEqual List.fill(2)(SupplierService.Notification.SupplierChanged(tessuti.id))
    }
  }

  "GET /orders/page on Postgres" should "search by customer, filter by status, and complete only the orders of the page" in withDatabase { pool =>
    val ids = TestIds()
    val customerId = UUID.fromString("00000000-0000-0000-0000-000000000c0a").nn
    val request = OrderRequest.example.copy(
      customerId = customerId,
      manufacturings = List(ManufacturingDto.example.copy(materials = None)),
    )
    val orders = List("ORD-9", "ORD-10", "ORD-1").map { number =>
      request
        .toDomain(ids.next(), number.refineUnsafe, () => ids.next(), MaterialCatalog(Map.empty))
        .fold(errors => fail(errors.toChain.toList.mkString(", ")), identity)
    }
    val customer = CustomerRequest.example
      .copy(businessName = Some("Cantiere Azzurro"))
      .toDomain(customerId)
      .fold(errors => fail(errors.toChain.toList.mkString(", ")), identity)
    (OrderApp.build(pool), CustomerApp.build(pool), MaterialApp.build(pool)).tupled.use { (store, customers, materials) =>
      val page = OrderHttpApi.pageLogic(store, customers, materials)
      val firstTwo = ListParams(None, Some(2), Some("azzurro ord-"), Some("number"), None)
      for
        _ <- CustomerApp.create(customers, customer).map(_ shouldEqual Right(()))
        _ <- orders.traverse((data, promised) => OrderApp.create(store, data, promised).map(_ shouldEqual Right(())))
        cancelled <- orders.lastOption.traverse((data, _) => OrderApp.delete(store, data.id, None))
        first <- page(firstTwo, None)
        last <- page(firstTwo.copy(offset = Some(2)), None)
        open <- page(firstTwo, Some("in_progress"))
        nobody <- page(firstTwo.copy(search = Some("rossini")), None)
        invalid <- page(firstTwo.copy(limit = Some(0)), Some("open"))
        active <- OrderApp.listActive(store)
      yield
        cancelled shouldEqual Some(Right(()))
        first.map(found => (found.items.map(_.number), found.total, found.offset)) shouldEqual Right((List("ORD-1", "ORD-9"), 3, 0))
        last.map(found => (found.items.map(_.number), found.offset)) shouldEqual Right((List("ORD-10"), 2))
        open.map(found => (found.items.map(_.number), found.total)) shouldEqual Right((List("ORD-9", "ORD-10"), 2))
        nobody.map(_.total) shouldEqual Right(0)
        invalid.leftMap((status, error) => (status.code, error.details.size)) shouldEqual Left((422, 2))
        active.flatMap(_.orderData).map(_.number: String) should contain theSameElementsAs List("ORD-9", "ORD-10")
      end for
    }
  }

  "JournalCheck on Postgres" should "read back every row the service wrote" in withDatabase { pool =>
    val write = SupplierApp.build(pool).use { store =>
      SupplierApp.create(store, tessuti) >> SupplierApp.create(store, ferramenta) >> SupplierApp.delete(store, ferramenta.id)
    }
    (write >> pool.use(JournalCheck.check)).map { reports =>
      val present = reports.collect { case (table, Some(report)) => table -> report }.toMap
      present.keySet should contain allOf ("suppliers.journal", "suppliers.outbox", "supplier_index.journal")
      present.values.forall(_.ok) shouldBe true
      present.get("suppliers.journal").map(report => (report.rows, report.streams)) shouldEqual Some((3L, 2L))
      reports.collect { case (table, None) => table } should contain("orders.journal")
    }
  }
end PostgresIntegrationTest
