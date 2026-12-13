package io.github.nicolasfara.rstmanager.warehouse.service

import java.time.Instant

import io.github.nicolasfara.rstmanager.service.registry.RegistryBackend
import io.github.nicolasfara.rstmanager.warehouse.domain.{ BusinessCalendar, ConsumptionReconciliation }
import io.github.nicolasfara.rstmanager.warehouse.domain.material.{ MaterialError, MaterialId, MaterialRecord, MaterialService }
import io.github.nicolasfara.rstmanager.work.domain.order.{ Order, OrderId }
import io.github.nicolasfara.rstmanager.work.service.OrderApp

import cats.Monoid
import cats.effect.IO
import cats.effect.std.Mutex
import cats.syntax.all.*
import org.typelevel.log4cats.slf4j.Slf4jLogger

/** Internal port the consumption reconciliation reads orders and materials through, and sets consumptions with (in process, no HTTP loopback). */
trait WarehouseConsumptionGateway:
  /** Every order id in the order registry (cancelled orders included). */
  def orderIds: IO[List[OrderId]]

  /** The order, if it exists. */
  def loadOrder(orderId: OrderId): IO[Option[Order]]

  /** The existing orders among `ids`, in the order of `ids`; by default one [[loadOrder]] each. */
  def loadOrders(ids: List[OrderId]): IO[List[(OrderId, Order)]] = ids.traverse(id => loadOrder(id).map(_.tupleLeft(id))).map(_.flatten)

  /** Every material, archived ones included. */
  def listMaterials: IO[List[MaterialRecord]]

  /** Sends `command` to material `materialId` under `commandId`. */
  def setConsumption(materialId: MaterialId, command: MaterialService.Command.SetConsumption, commandId: String): IO[Either[MaterialError, Unit]]
end WarehouseConsumptionGateway

object WarehouseConsumptionGateway:
  /** The gateway over the order and material backends of this process. */
  def fromStores(orders: OrderApp.Store, materials: MaterialApp.Store): WarehouseConsumptionGateway =
    new WarehouseConsumptionGateway:
      override def orderIds: IO[List[OrderId]] = RegistryBackend.ids(orders.registry).map(_.toList.sortBy(_.toString).map(OrderId(_)))

      override def loadOrder(orderId: OrderId): IO[Option[Order]] = OrderApp.get(orders, orderId)

      override def loadOrders(ids: List[OrderId]): IO[List[(OrderId, Order)]] =
        OrderApp.getMany(orders, ids).map(found => ids.flatMap(id => found.get(id).tupleLeft(id)))

      override def listMaterials: IO[List[MaterialRecord]] = MaterialApp.listAll(materials).map(_.map(_.material))

      override def setConsumption(
          materialId: MaterialId,
          command: MaterialService.Command.SetConsumption,
          commandId: String,
      ): IO[Either[MaterialError, Unit]] =
        MaterialApp.setConsumption(materials, materialId, command, commandId)
end WarehouseConsumptionGateway

/**
 * What a reconciliation did.
 *
 * @param applied
 *   Consumptions set (or reversed) on a material.
 * @param unknownMaterials
 *   Consumptions skipped because their material does not exist in the warehouse.
 * @param failed
 *   Steps (or whole orders) that failed: rejected by the material, or an unexpected error. They are retried by the next reconciliation.
 */
final case class ReconciliationSummary(applied: Int, unknownMaterials: Int, failed: Int) derives CanEqual

object ReconciliationSummary:
  val empty: ReconciliationSummary = ReconciliationSummary(0, 0, 0)
  val oneApplied: ReconciliationSummary = ReconciliationSummary(1, 0, 0)
  val oneUnknownMaterial: ReconciliationSummary = ReconciliationSummary(0, 1, 0)
  val oneFailed: ReconciliationSummary = ReconciliationSummary(0, 0, 1)

  given Monoid[ReconciliationSummary] = Monoid.instance(
    empty,
    (left, right) => ReconciliationSummary(left.applied + right.applied, left.unknownMaterials + right.unknownMaterials, left.failed + right.failed),
  )

/**
 * Keeps the automatic consumptions of the warehouse in line with the orders: the materials of every completed order manufacturing are consumed from
 * the day it was completed, and the consumption is reversed when the manufacturing is reopened or removed (see the pure
 * [[ConsumptionReconciliation]]).
 *
 * It runs after every batch of order notifications ([[io.github.nicolasfara.rstmanager.planning.service.PlanningDependencyConsumer]]), once at
 * startup and once a day ([[WarehouseDailyReconciler]]). Reconciliations run one at a time (a mutex), so two of them never plan from the same stale
 * materials. Each reads the materials once and the orders in one batch. They never fail: an unknown material is skipped with a warning, a rejected or
 * failing step is logged and left to the next reconciliation, and the other steps go on.
 *
 * Each step is sent under a deterministic command id (order, material, manufacturing, ledger size, quantity, day), so a step sent twice for the same
 * ledger is handled once by the material backend, while a later step that sets the same quantity again (completed, reopened, and completed again the
 * same day) gets a new id because the ledger has grown.
 */
final class WarehouseConsumptionReconciler private (gateway: WarehouseConsumptionGateway, now: IO[Instant], mutex: Mutex[IO]):
  import WarehouseConsumptionReconciler.*

  /** Reconciles the consumptions of `orderId`; an order that cannot be loaded keeps its consumptions. */
  def reconcileOrder(orderId: OrderId): IO[ReconciliationSummary] = reconcileOrders(List(orderId))

  /** Reconciles the consumptions of `orderIds` (each once, in order) against one read of the materials; orders that cannot be loaded keep theirs. */
  def reconcileOrders(orderIds: List[OrderId]): IO[ReconciliationSummary] =
    val ids = orderIds.distinct
    mutex.lock
      .surround(reconcile(ids))
      .handleErrorWith(failure(ids match
        case List(id) => s"order $id"
        case _ => s"orders ${ids.mkString(", ")}"))

  /** Reconciles every order of the registry against one read of the materials. */
  def reconcileAll: IO[ReconciliationSummary] =
    mutex.lock
      .surround(
        for
          ids <- gateway.orderIds
          summary <- reconcile(ids)
          _ <- logger.info(
            s"Warehouse consumption reconciliation of ${ids.size} orders: ${summary.applied} applied, ${summary.unknownMaterials} unknown materials, " +
              s"${summary.failed} failed.",
          )
        yield summary,
      )
      .handleErrorWith(failure("every order"))

  /**
   * Reconciles `ids` against one read of the materials and one batched read of the orders. The materials are indexed once: by id, and by the orders
   * they hold consumptions of, so each order only looks at its own materials.
   */
  private def reconcile(ids: List[OrderId]): IO[ReconciliationSummary] =
    for
      materials <- gateway.listMaterials
      orders <- gateway.loadOrders(ids).map(_.toMap)
      byId = materials.map(material => material.info.id -> material).toMap
      byOrder = consumersByOrder(materials)
      summaries <- ids.traverse { id =>
        orders.get(id) match
          case None => logger.warn(s"Order $id not found: its warehouse consumptions are kept as they are.").as(ReconciliationSummary.empty)
          case Some(order) => reconcileWith(id, order, byOrder.getOrElse(id, Nil), byId).handleErrorWith(failure(s"order $id"))
      }
    yield summaries.combineAll

  /** Reconciles `order` with the materials holding its consumptions (`consumers`); `byId` names every material it may need. */
  private def reconcileWith(
      orderId: OrderId,
      order: Order,
      consumers: List[MaterialRecord],
      byId: Map[MaterialId, MaterialRecord],
  ): IO[ReconciliationSummary] =
    now.flatMap { instant =>
      val steps = ConsumptionReconciliation.plan(
        ConsumptionReconciliation.desired(orderId, order),
        ConsumptionReconciliation.applied(orderId, consumers),
        BusinessCalendar.day(instant),
      )
      steps.foldMapM { (materialId, command) =>
        byId.get(materialId) match
          case None =>
            logger
              .warn(s"Order $orderId manufacturing ${command.ref.manufacturingId} uses material $materialId, which is not in the warehouse: skipped.")
              .as(ReconciliationSummary.oneUnknownMaterial)
          case Some(material) => send(material, command)
      }
    }

  private def send(material: MaterialRecord, command: MaterialService.Command.SetConsumption): IO[ReconciliationSummary] =
    val materialId = material.info.id
    val id = commandId(materialId, command, material.ledger.movements.size)
    val step = s"consumption of material $materialId by order ${command.ref.orderId} manufacturing ${command.ref.manufacturingId}"
    gateway.setConsumption(materialId, command, id).attempt.flatMap {
      case Right(Right(())) =>
        logger.info(s"Set $step to ${command.quantity.toDecimalString} from ${command.on}.").as(ReconciliationSummary.oneApplied)
      case Right(Left(error)) => logger.warn(s"Could not set $step: rejected with $error.").as(ReconciliationSummary.oneFailed)
      case Left(error) => logger.error(error)(s"Could not set $step.").as(ReconciliationSummary.oneFailed)
    }
end WarehouseConsumptionReconciler

object WarehouseConsumptionReconciler:
  private val logger = Slf4jLogger.getLogger[IO]

  /** A reconciler over `gateway`, taking the business day of a reversal from `now`. */
  def make(gateway: WarehouseConsumptionGateway, now: IO[Instant]): IO[WarehouseConsumptionReconciler] =
    Mutex[IO].map(new WarehouseConsumptionReconciler(gateway, now, _))

  /** The reconciler over the order and material backends of this process, on the real clock. */
  def live(orders: OrderApp.Store, materials: MaterialApp.Store): IO[WarehouseConsumptionReconciler] =
    make(WarehouseConsumptionGateway.fromStores(orders, materials), IO.realTimeInstant)

  /** The command id of one step: the same step on the same ledger always gets the same id. */
  private[service] def commandId(materialId: MaterialId, command: MaterialService.Command.SetConsumption, ledgerSize: Int): String =
    s"warehouse-consumption-${command.ref.orderId}-$materialId-${command.ref.manufacturingId}-$ledgerSize-${command.quantity.toDecimalString}-${command.on}"

  /** The materials holding a consumption of each order: [[ConsumptionReconciliation.applied]] of an order needs no other material. */
  private[service] def consumersByOrder(materials: List[MaterialRecord]): Map[OrderId, List[MaterialRecord]] =
    materials
      .flatMap(material => material.ledger.consumptions.keySet.map(_.orderId).toList.map(_ -> material))
      .groupMap(_._1)(_._2)

  private def failure(scope: String)(error: Throwable): IO[ReconciliationSummary] =
    logger
      .error(error)(s"Warehouse consumption reconciliation of $scope failed; the next reconciliation retries it.")
      .as(ReconciliationSummary.oneFailed)
end WarehouseConsumptionReconciler
