package io.github.nicolasfara.rstmanager.hr.service

import io.github.nicolasfara.rstmanager.hr.domain.*
import io.github.nicolasfara.rstmanager.hr.domain.events.EmployeeEvent
import io.github.nicolasfara.rstmanager.service.codecs.HrCodecs.given
import io.github.nicolasfara.rstmanager.service.registry.{ EntityCommands, RegistryBackend, StreamReader }

import cats.effect.{ IO, Resource }
import edomata.backend.Backend
import edomata.backend.eventsourcing.Backend as EventSourcedBackend
import edomata.core.{ CommandMessage, DomainService }
import edomata.skunk.{ BackendCodec, CirceCodec, SkunkDriver }
import skunk.Session

/**
 * Application backend for the employee CRUD API: an [[EmployeeAggregate]] stream per id plus a durable id registry.
 *
 * `create`/`delete` keep the registry in sync with the entity commands; `list` reads the registry then loads each active record.
 */
object EmployeeApp:
  given BackendCodec[EmployeeEvent] = CirceCodec.jsonb
  given BackendCodec[EmployeeService.Notification] = CirceCodec.jsonb

  type EntityBackend = EventSourcedBackend[IO, EmployeeAggregate, EmployeeEvent, EmployeeError, EmployeeService.Notification]

  final case class Store(
      entity: EntityBackend,
      registry: RegistryBackend.Backend,
      reader: StreamReader[EmployeeAggregate, EmployeeEvent, EmployeeError],
  ):
    /** The employee service, compiled once. */
    lazy val service: DomainService[IO, CommandMessage[EmployeeService.Command], EmployeeError] = entity.compile(EmployeeService[IO])

  def build(pool: Resource[IO, Session[IO]]): Resource[IO, Store] =
    for
      entity <- Backend
        .builder(EmployeeService)
        .use(SkunkDriver("employees", pool))
        .inMemSnapshot(200)
        .withRetryConfig(retryInitialDelay = EntityCommands.retryInitialDelay)
        .build
      registry <- RegistryBackend.build("employee_index", pool)
      reader <- Resource.eval(StreamReader[EmployeeAggregate, EmployeeEvent, EmployeeError]("employees", pool, StreamReader.entityCacheSize))
    yield Store(entity, registry, reader)

  /**
   * Creates the employee, its id registered first (see [[RegistryBackend.createListed]]): the creation notification triggers the workforce planning
   * recalculation (outbox consumer), which reads the employees through this index.
   */
  def create(store: Store, employee: Employee): IO[Either[EmployeeError, Unit]] =
    RegistryBackend.createListed(store.registry, employee.id.value)(dispatch(store, employee.id, EmployeeService.Command.Create(employee)))

  def update(store: Store, employee: Employee): IO[Either[EmployeeError, Unit]] =
    dispatch(store, employee.id, EmployeeService.Command.Update(employee))

  def delete(store: Store, id: EmployeeId): IO[Either[EmployeeError, Unit]] =
    dispatch(store, id, EmployeeService.Command.Delete).flatTap {
      case Right(_) => RegistryBackend.deregister(store.registry, id.value)
      case Left(_) => IO.unit
    }

  def get(store: Store, id: EmployeeId): IO[Option[Employee]] = getMany(store, List(id)).map(_.get(id))

  /** The active entities among `ids`, read in a single query. */
  def getMany(store: Store, ids: List[EmployeeId]): IO[Map[EmployeeId, Employee]] =
    store.reader.valid(ids)(_.toString).map(_.collect { case (id, EmployeeAggregate.Active(employee)) => id -> employee })

  def exists(store: Store, id: EmployeeId): IO[Boolean] = get(store, id).map(_.isDefined)

  def list(store: Store): IO[List[Employee]] =
    RegistryBackend.ids(store.registry).map(_.toList.map(EmployeeId(_))).flatMap(ids => getMany(store, ids).map(found => ids.flatMap(found.get)))

  private def dispatch(store: Store, id: EmployeeId, command: EmployeeService.Command): IO[Either[EmployeeError, Unit]] =
    EntityCommands.dispatch(store.service, id.toString, command)
end EmployeeApp
