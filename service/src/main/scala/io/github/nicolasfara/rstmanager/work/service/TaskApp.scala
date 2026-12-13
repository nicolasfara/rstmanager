package io.github.nicolasfara.rstmanager.work.service

import io.github.nicolasfara.rstmanager.service.codecs.WorkCodecs.given
import io.github.nicolasfara.rstmanager.service.registry.{ EntityCommands, RegistryBackend, StreamReader }
import io.github.nicolasfara.rstmanager.work.domain.task.*
import io.github.nicolasfara.rstmanager.work.domain.task.events.TaskEvent

import cats.effect.{ IO, Resource }
import edomata.backend.Backend
import edomata.backend.eventsourcing.Backend as EventSourcedBackend
import edomata.core.{ CommandMessage, DomainService }
import edomata.skunk.{ BackendCodec, CirceCodec, SkunkDriver }
import skunk.Session

/** Application backend for the task catalog CRUD API: a [[TaskAggregate]] stream per id plus a durable id registry. */
object TaskApp:
  given BackendCodec[TaskEvent] = CirceCodec.jsonb
  given BackendCodec[TaskService.Notification] = CirceCodec.jsonb

  type EntityBackend = EventSourcedBackend[IO, TaskAggregate, TaskEvent, TaskError, TaskService.Notification]

  final case class Store(entity: EntityBackend, registry: RegistryBackend.Backend, reader: StreamReader[TaskAggregate, TaskEvent, TaskError]):
    /** The task service, compiled once. */
    lazy val service: DomainService[IO, CommandMessage[TaskService.Command], TaskError] = entity.compile(TaskService[IO])

  def build(pool: Resource[IO, Session[IO]]): Resource[IO, Store] =
    for
      entity <- Backend
        .builder(TaskService)
        .use(SkunkDriver("tasks", pool))
        .inMemSnapshot(200)
        .withRetryConfig(retryInitialDelay = EntityCommands.retryInitialDelay)
        .build
      registry <- RegistryBackend.build("task_index", pool)
      reader <- Resource.eval(StreamReader[TaskAggregate, TaskEvent, TaskError]("tasks", pool, StreamReader.entityCacheSize))
    yield Store(entity, registry, reader)

  /** Creates the task, its id registered first (see [[RegistryBackend.createListed]]). */
  def create(store: Store, task: Task): IO[Either[TaskError, Unit]] =
    RegistryBackend.createListed(store.registry, task.id.value)(dispatch(store, task.id, TaskService.Command.Create(task)))

  def update(store: Store, task: Task): IO[Either[TaskError, Unit]] =
    dispatch(store, task.id, TaskService.Command.Update(task))

  def delete(store: Store, id: TaskId): IO[Either[TaskError, Unit]] =
    dispatch(store, id, TaskService.Command.Delete).flatTap {
      case Right(_) => RegistryBackend.deregister(store.registry, id.value)
      case Left(_) => IO.unit
    }

  def get(store: Store, id: TaskId): IO[Option[Task]] = getMany(store, List(id)).map(_.get(id))

  /** The active entities among `ids`, read in a single query. */
  def getMany(store: Store, ids: List[TaskId]): IO[Map[TaskId, Task]] =
    store.reader.valid(ids)(_.toString).map(_.collect { case (id, TaskAggregate.Active(task)) => id -> task })

  def exists(store: Store, id: TaskId): IO[Boolean] = get(store, id).map(_.isDefined)

  def list(store: Store): IO[List[Task]] =
    RegistryBackend.ids(store.registry).map(_.toList.map(TaskId(_))).flatMap(ids => getMany(store, ids).map(found => ids.flatMap(found.get)))

  private def dispatch(store: Store, id: TaskId, command: TaskService.Command): IO[Either[TaskError, Unit]] =
    EntityCommands.dispatch(store.service, id.toString, command)
end TaskApp
