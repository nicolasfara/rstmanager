package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.{ DelayedManufacturingDto, DelayedOrderDto, ManufacturingResponse, OrderResponse }
import io.github.nicolasfara.rstmanager.api.list.ListSearch

import io.gitbub.nicolasfara.rstmanager.Equality.given

/**
 * Pure (DOM-free) grouping of the planning delays shown by the "Ritardi da verificare" section: one group per order, with the order's own delay (if
 * any) and its late manufacturings. An order with only late manufacturings still gets its group.
 */
object PlanningDelays:

  /** A late manufacturing with its data, when the loaded order still contains it. */
  final case class ManufacturingDelay(delay: DelayedManufacturingDto, manufacturing: Option[ManufacturingResponse]):

    /** How many days the estimate slips past the deadline (`None` when a date cannot be read). */
    def slipDays: Option[Int] = Formats.daysUntil(delay.expectedCompletionDate, delay.computedCompletionDate)

  /** The delays of one order: `order` when loaded, its own `orderDelay`, its late `manufacturings` (most slipping first). */
  final case class DelayGroup(
      orderId: UUID,
      order: Option[OrderResponse],
      orderDelay: Option[DelayedOrderDto],
      manufacturings: List[ManufacturingDelay],
  ):

    /** The largest slip in days among the order delay and the manufacturing delays (0 when none can be read). */
    def slipDays: Int =
      val orderSlip = orderDelay.flatMap(d => Formats.daysUntil(d.expectedDeliveryDate, d.promisedDeliveryDate))
      (orderSlip.toList ++ manufacturings.flatMap(_.slipDays)).maxOption.getOrElse(0)
  end DelayGroup

  /** Groups the delays by order: orders with their own delay first, then by largest slip (descending); ties keep the plan's order. */
  def groups(
      orderDelays: List[DelayedOrderDto],
      manufacturingDelays: List[DelayedManufacturingDto],
      orders: Map[UUID, OrderResponse],
  ): List[DelayGroup] =
    val orderIds = (orderDelays.map(_.orderId) ++ manufacturingDelays.map(_.orderId)).distinct
    val all = orderIds.map { orderId =>
      val order = orders.get(orderId)
      val late = manufacturingDelays
        .filter(_.orderId == orderId)
        .distinctBy(_.manufacturingId)
        .map(delay => ManufacturingDelay(delay, order.flatMap(_.manufacturings.find(_.id == delay.manufacturingId))))
        .sortBy(m => -m.slipDays.getOrElse(0))
      DelayGroup(orderId, order, orderDelays.find(_.orderId == orderId), late)
    }
    all.sortBy(group => (group.orderDelay.isEmpty, -group.slipDays))
  end groups

  /**
   * The texts a group is searched in: its order (as [[ListSearch.order]]; the customer alone while the order is not loaded) and the late
   * manufacturings' codes.
   */
  def searchFields(g: DelayGroup, customer: Option[String]): List[String] =
    (g.order.fold(customer.toList)(ListSearch.order(_, customer)) ++ g.manufacturings.flatMap(m =>
      m.manufacturing.toList.flatMap(mf => mf.code :: mf.description.toList),
    )).distinct
end PlanningDelays
