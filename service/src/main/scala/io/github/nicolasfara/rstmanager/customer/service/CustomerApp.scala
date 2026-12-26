package io.github.nicolasfara.rstmanager.customer.service

import io.github.nicolasfara.rstmanager.customer.domain.*
import io.github.nicolasfara.rstmanager.customer.domain.events.CustomerEvent
import io.github.nicolasfara.rstmanager.service.codecs.CustomerCodecs.given
import io.github.nicolasfara.rstmanager.service.registry.{ EntityCommands, RegistryBackend, StreamReader }

import cats.effect.{ IO, Resource }
import edomata.backend.Backend
import edomata.backend.eventsourcing.Backend as EventSourcedBackend
import edomata.core.{ CommandMessage, DomainService }
import edomata.skunk.{ BackendCodec, CirceCodec, SkunkDriver }
import skunk.Session

/** Application backend for the customer CRUD API: a [[CustomerAggregate]] stream per id plus a durable id registry. */
object CustomerApp:
  given BackendCodec[CustomerEvent] = CirceCodec.jsonb
  given BackendCodec[CustomerService.Notification] = CirceCodec.jsonb

  type EntityBackend = EventSourcedBackend[IO, CustomerAggregate, CustomerEvent, CustomerError, CustomerService.Notification]

  final case class Store(
      entity: EntityBackend,
      registry: RegistryBackend.Backend,
      reader: StreamReader[CustomerAggregate, CustomerEvent, CustomerError],
  ):
    /** The customer service, compiled once. */
    lazy val service: DomainService[IO, CommandMessage[CustomerService.Command], CustomerError] = entity.compile(CustomerService[IO])

  def build(pool: Resource[IO, Session[IO]]): Resource[IO, Store] =
    for
      entity <- Backend
        .builder(CustomerService)
        .use(SkunkDriver("customers", pool))
        .inMemSnapshot(200)
        .withRetryConfig(retryInitialDelay = EntityCommands.retryInitialDelay)
        .build
      registry <- RegistryBackend.build("customer_index", pool)
      reader <- Resource.eval(StreamReader[CustomerAggregate, CustomerEvent, CustomerError]("customers", pool, StreamReader.entityCacheSize))
    yield Store(entity, registry, reader)

  /** Creates the customer, its id registered first (see [[RegistryBackend.createListed]]). */
  def create(store: Store, customer: Customer): IO[Either[CustomerError, Unit]] =
    RegistryBackend.createListed(store.registry, customer.id.value)(dispatch(store, customer.id, CustomerService.Command.Create(customer)))

  def update(store: Store, customer: Customer): IO[Either[CustomerError, Unit]] =
    dispatch(store, customer.id, CustomerService.Command.Update(customer))

  def delete(store: Store, id: CustomerId): IO[Either[CustomerError, Unit]] =
    dispatch(store, id, CustomerService.Command.Delete).flatTap {
      case Right(_) => RegistryBackend.deregister(store.registry, id.value)
      case Left(_) => IO.unit
    }

  def get(store: Store, id: CustomerId): IO[Option[Customer]] = getMany(store, List(id)).map(_.get(id))

  /** The active entities among `ids`, read in a single query. */
  def getMany(store: Store, ids: List[CustomerId]): IO[Map[CustomerId, Customer]] =
    store.reader.valid(ids)(_.toString).map(_.collect { case (id, CustomerAggregate.Active(customer)) => id -> customer })

  def exists(store: Store, id: CustomerId): IO[Boolean] = get(store, id).map(_.isDefined)

  def list(store: Store): IO[List[Customer]] =
    RegistryBackend.ids(store.registry).map(_.toList.map(CustomerId(_))).flatMap(ids => getMany(store, ids).map(found => ids.flatMap(found.get)))

  private def dispatch(store: Store, id: CustomerId, command: CustomerService.Command): IO[Either[CustomerError, Unit]] =
    EntityCommands.dispatch(store.service, id.toString, command)
end CustomerApp
