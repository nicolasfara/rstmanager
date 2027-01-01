package io.github.nicolasfara.rstmanager.work.service

import java.time.ZonedDateTime

import io.github.nicolasfara.rstmanager.service.codecs.WorkCodecs.given
import io.github.nicolasfara.rstmanager.service.registry.{ EntityCommands, RegistryBackend, StreamReader }
import io.github.nicolasfara.rstmanager.work.domain.order.*
import io.github.nicolasfara.rstmanager.work.domain.order.events.OrderEvent

import cats.effect.{ IO, Resource }
import cats.effect.std.Mutex
import edomata.backend.Backend
import edomata.backend.eventsourcing.Backend as EventSourcedBackend
import edomata.core.{ CommandMessage, DomainService }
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

  /**
   * Folded orders the command handler keeps in memory: an order outside of them is replayed from its whole stream (every progress update is an
   * event), so they match the order counts of the read side rather than the small catalogs.
   */
  private val commandCacheSize: Int = 2000

  /** `numbering` serializes the creations, so two concurrent ones never get the same number ([[withNextNumber]]). */
  final case class Store(
      entity: EntityBackend,
      registry: RegistryBackend.Backend,
      reader: StreamReader[Order, OrderEvent, OrderError],
      numbering: Mutex[IO],
  ):
    /** The order service, compiled once. */
    lazy val service: DomainService[IO, CommandMessage[OrderService.Command], OrderError] = entity.compile(OrderService[IO])

  def build(pool: Resource[IO, Session[IO]]): Resource[IO, Store] =
    for
      entity <- Backend
        .builder(OrderService)
        .use(SkunkDriver("orders", pool))
        .inMemSnapshot(commandCacheSize)
        .withRetryConfig(retryInitialDelay = EntityCommands.retryInitialDelay)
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
   * Creates the order, its id registered first (see [[RegistryBackend.createListed]]): the creation notification triggers the planning recalculation
   * (outbox consumer), which reads the open orders through this index.
   */
  def create(store: Store, data: OrderData, promisedDeliveryDate: ZonedDateTime): IO[Either[OrderError, Unit]] =
    RegistryBackend.createListed(store.registry, data.id.value)(dispatch(store, data.id, OrderService.Command.Create(data, promisedDeliveryDate)))

  /** Dispatches any order lifecycle command (suspend, complete, deliver, change priority, …). */
  def command(store: Store, id: OrderId, command: OrderService.Command): IO[Either[OrderError, Unit]] =
    dispatch(store, id, command).flatTap {
      // Orders cancelled before the index kept cancelled ids were deregistered; re-registering on reopen (idempotent) heals them.
      case Right(_) if command == OrderService.Command.Reopen => RegistryBackend.register(store.registry, id.value).void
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

  /** The orders still being worked on, in progress or suspended: unlike [[list]], it does not grow with the closed orders of the past years. */
  def listActive(store: Store): IO[List[Order]] = list(store).map(_.filter(isActive))

  private[service] def isActive(order: Order): Boolean = order match
    case Order.InProgressOrder(_, _) | Order.SuspendedOrder(_, _, _, _) => true
    case Order.NewOrder | Order.CompletedOrder(_, _, _) | Order.DeliveredOrder(_, _, _) | Order.CancelledOrder(_, _, _) => false

  private def dispatch(store: Store, id: OrderId, command: OrderService.Command): IO[Either[OrderError, Unit]] =
    EntityCommands.dispatch(store.service, id.toString, command)
end OrderApp
