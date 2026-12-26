package io.github.nicolasfara.rstmanager.warehouse.service

import io.github.nicolasfara.rstmanager.service.codecs.WarehouseCodecs.given
import io.github.nicolasfara.rstmanager.service.registry.{ EntityCommands, RegistryBackend, StreamReader }
import io.github.nicolasfara.rstmanager.warehouse.domain.deliverynote.*
import io.github.nicolasfara.rstmanager.warehouse.domain.deliverynote.events.DeliveryNoteEvent

import cats.effect.{ IO, Resource }
import edomata.backend.Backend
import edomata.backend.eventsourcing.Backend as EventSourcedBackend
import edomata.core.{ CommandMessage, DomainService }
import edomata.skunk.{ BackendCodec, CirceCodec, SkunkDriver }
import io.github.iltotore.iron.:|
import skunk.Session

/**
 * Application backend for the delivery note (DDT) API: a [[DeliveryNoteAggregate]] stream per id plus a durable id registry.
 *
 * Cancelling keeps the id registered: cancelled notes stay readable ([[find]], [[listAll]]) for the history. The purchases a note brings are recorded
 * on the materials by [[WarehouseDeliveryNoteReconciler]], never here.
 */
object DeliveryNoteApp:
  given BackendCodec[DeliveryNoteEvent] = CirceCodec.jsonb
  given BackendCodec[DeliveryNoteService.Notification] = CirceCodec.jsonb

  type EntityBackend = EventSourcedBackend[IO, DeliveryNoteAggregate, DeliveryNoteEvent, DeliveryNoteError, DeliveryNoteService.Notification]

  final case class Store(
      entity: EntityBackend,
      registry: RegistryBackend.Backend,
      reader: StreamReader[DeliveryNoteAggregate, DeliveryNoteEvent, DeliveryNoteError],
  ):
    /** The delivery note service, compiled once. */
    lazy val service: DomainService[IO, CommandMessage[DeliveryNoteService.Command], DeliveryNoteError] =
      entity.compile(DeliveryNoteService[IO])

  def build(pool: Resource[IO, Session[IO]]): Resource[IO, Store] =
    for
      entity <- Backend
        .builder(DeliveryNoteService)
        .use(SkunkDriver("delivery_notes", pool))
        .inMemSnapshot(500)
        .withRetryConfig(retryInitialDelay = EntityCommands.retryInitialDelay)
        .build
      registry <- RegistryBackend.build("delivery_note_index", pool)
      reader <- Resource.eval(
        StreamReader[DeliveryNoteAggregate, DeliveryNoteEvent, DeliveryNoteError]("delivery_notes", pool, StreamReader.entityCacheSize),
      )
    yield Store(entity, registry, reader)

  /** Registers the note, its id registered in the index first (see [[RegistryBackend.createListed]]). */
  def register(store: Store, info: DeliveryNoteInfo): IO[Either[DeliveryNoteError, Unit]] =
    RegistryBackend.createListed(store.registry, info.id.value)(dispatch(store, info.id, DeliveryNoteService.Command.Register(info)))

  def change(store: Store, info: DeliveryNoteInfo): IO[Either[DeliveryNoteError, Unit]] =
    dispatch(store, info.id, DeliveryNoteService.Command.Change(info))

  /** Cancels the note; its id stays in the registry. */
  def cancel(store: Store, id: DeliveryNoteId, reason: String :| CancellationReason): IO[Either[DeliveryNoteError, Unit]] =
    dispatch(store, id, DeliveryNoteService.Command.Cancel(reason))

  /** The note, registered or cancelled. */
  def find(store: Store, id: DeliveryNoteId): IO[Option[DeliveryNoteAggregate]] = findMany(store, List(id)).map(_.get(id))

  /** The notes among `ids`, registered or cancelled, read in a single query. */
  def findMany(store: Store, ids: List[DeliveryNoteId]): IO[Map[DeliveryNoteId, DeliveryNoteAggregate]] =
    store.reader
      .valid(ids)(_.toString)
      .map(_.collect { case (id, note @ (DeliveryNoteAggregate.Registered(_) | DeliveryNoteAggregate.Cancelled(_, _, _))) =>
        id -> note
      })

  /** Every note id of the registry, in a stable order. */
  def ids(store: Store): IO[List[DeliveryNoteId]] = RegistryBackend.ids(store.registry).map(_.toList.sortBy(_.toString).map(DeliveryNoteId(_)))

  /** Every note, cancelled ones included. */
  def listAll(store: Store): IO[List[DeliveryNoteAggregate]] = ids(store).flatMap(ids => findMany(store, ids).map(found => ids.flatMap(found.get)))

  private def dispatch(store: Store, id: DeliveryNoteId, command: DeliveryNoteService.Command): IO[Either[DeliveryNoteError, Unit]] =
    EntityCommands.dispatch(store.service, id.toString, command)
end DeliveryNoteApp
