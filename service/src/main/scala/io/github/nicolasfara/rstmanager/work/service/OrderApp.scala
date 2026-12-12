package io.github.nicolasfara.rstmanager.work.service

import java.time.Instant
import java.util.UUID

import scala.concurrent.duration.*

import io.github.nicolasfara.rstmanager.service.codecs.WorkCodecs.given
import io.github.nicolasfara.rstmanager.service.registry.{ RegistryBackend, StreamReader }
import io.github.nicolasfara.rstmanager.work.domain.order.*
import io.github.nicolasfara.rstmanager.work.domain.order.events.OrderEvent

import cats.effect.{ IO, Resource }
import cats.effect.std.Mutex
import cats.syntax.all.*
import com.github.nscala_time.time.Imports.DateTime
import edomata.backend.Backend
import edomata.backend.eventsourcing.Backend as EventSourcedBackend
import edomata.core.CommandMessage
import edomata.skunk.{ BackendCodec, CirceCodec, SkunkDriver }
import io.github.iltotore.iron.*
import skunk.Session

/**
 * Application backend for the order CRUD API, wired to the existing event-sourced [[OrderService]] plus a durable id registry. "Delete" maps to the
 * domain `Cancel` transition; the id stays in the collection index so cancelled orders remain listable (and reopenable).
 */
object OrderApp:
  given BackendCodec[OrderEvent] = CirceCodec.jsonb
  given BackendCodec[OrderService.Notification] = CirceCodec.jsonb

  type EntityBackend = EventSourcedBackend[IO, Order, OrderEvent, OrderError, OrderService.Notification]

  /** `numbering` serializes the creations, so two concurrent ones never get the same number ([[withNextNumber]]). */
  final case class Store(
      entity: EntityBackend,
      registry: RegistryBackend.Backend,
      reader: StreamReader[Order, OrderEvent, OrderError],
      numbering: Mutex[IO],
  )

  def build(pool: Resource[IO, Session[IO]]): Resource[IO, Store] =
    for
      entity <- Backend
        .builder(OrderService)
        .use(SkunkDriver("orders", pool))
        .inMemSnapshot(200)
        .withRetryConfig(retryInitialDelay = 2.seconds)
        .build
      registry <- RegistryBackend.build("order_index", pool)
      reader <- Resource.eval(StreamReader[Order, OrderEvent, OrderError]("orders", pool, StreamReader.entityCacheSize))
      numbering <- Resource.eval(Mutex[IO])
    yield Store(entity, registry, reader, numbering)

  /**
   * Runs `create` with the next order number of `year` ([[OrderNumbers.next]] over every order, cancelled ones included). Creations run one at a time
   * until `create` completes, so the order it creates is already listed when the next one picks its number.
   */
  def withNextNumber[A](store: Store, year: Int)(create: (String :| OrderNumber) => IO[A]): IO[A] =
    store.numbering.lock.surround(nextNumber(store, year).flatMap(create))

  /**
   * The number the next order created in `year` would get, without reserving it: a preview for the create form, which a concurrent creation can
   * overtake.
   */
  def nextNumber(store: Store, year: Int): IO[String :| OrderNumber] =
    list(store).map(orders => OrderNumbers.next(year, orders.flatMap(_.orderData).map(_.number)))

  /**
   * The id is registered *before* dispatching: the creation notification triggers the planning recalculation (outbox consumer), which reads the open
   * orders through this index — registering afterwards would race it and produce an empty plan. A rejected create deregisters the id again; in the
   * meantime the dangling id is harmless because [[list]] drops ids without a valid aggregate.
   */
  def create(store: Store, data: OrderData, promisedDeliveryDate: DateTime): IO[Either[OrderError, Unit]] =
    RegistryBackend.register(store.registry, data.id.value) *>
      dispatch(store, data.id, OrderService.Command.Create(data, promisedDeliveryDate)).flatTap {
        case Right(_) => IO.unit
        case Left(_) => RegistryBackend.deregister(store.registry, data.id.value)
      }

  /** Dispatches any order lifecycle command (suspend, complete, deliver, change priority, …). */
  def command(store: Store, id: OrderId, command: OrderService.Command): IO[Either[OrderError, Unit]] =
    dispatch(store, id, command).flatTap {
      // Orders cancelled before the index kept cancelled ids were deregistered; re-registering on reopen (idempotent) heals them.
      case Right(_) if command == OrderService.Command.Reopen => RegistryBackend.register(store.registry, id.value)
      case _ => IO.unit
    }

  /**
   * Cancels the order. The id is intentionally kept in the collection index: consumers that only want open orders (e.g. planning) already filter by
   * state, while the orders list must keep showing cancelled orders so they can be inspected and reopened.
   */
  def delete(store: Store, id: OrderId, reason: Option[String :| CancellationReason]): IO[Either[OrderError, Unit]] =
    dispatch(store, id, OrderService.Command.Cancel(reason))

  def get(store: Store, id: OrderId): IO[Option[Order]] = getMany(store, List(id)).map(_.get(id))

  /** The existing orders among `ids`, read in a single query. */
  def getMany(store: Store, ids: List[OrderId]): IO[Map[OrderId, Order]] =
    store.reader.valid(ids)(_.toString).map(_.filter((_, order) => order != Order.NewOrder))

  def exists(store: Store, id: OrderId): IO[Boolean] = get(store, id).map(_.isDefined)

  def list(store: Store): IO[List[Order]] =
    RegistryBackend.ids(store.registry).map(_.toList.map(OrderId(_))).flatMap(ids => getMany(store, ids).map(found => ids.flatMap(found.get)))

  private def dispatch(store: Store, id: OrderId, command: OrderService.Command): IO[Either[OrderError, Unit]] =
    val service = store.entity.compile(OrderService[IO])
    for
      commandId <- IO(UUID.randomUUID().nn.toString)
      now <- IO(Instant.now().nn)
      result <- service(CommandMessage(commandId, now, id.toString, command))
    yield result.bimap(_.head, _ => ())
end OrderApp
