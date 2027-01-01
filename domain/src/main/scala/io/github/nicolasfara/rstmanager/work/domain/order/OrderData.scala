package io.github.nicolasfara.rstmanager.work.domain.order

import java.time.ZonedDateTime
import java.util.UUID

import io.github.nicolasfara.rstmanager.customer.domain.CustomerId
import io.github.nicolasfara.rstmanager.warehouse.domain.Amount
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.{ ManufacturingStatus, ScheduledManufacturing, ScheduledManufacturingId }
import io.github.nicolasfara.rstmanager.work.domain.order.OrderDependencies.*

import cats.data.NonEmptyList
import io.github.iltotore.iron.*
import io.github.iltotore.iron.constraint.all.*
import monocle.syntax.all.*

/** Unique identifier of an order: a distinct type, so it cannot be mixed up with the other identifiers. */
opaque type OrderId = UUID

object OrderId:
  /** Wraps an existing UUID. */
  def apply(value: UUID): OrderId = value

  extension (id: OrderId)
    /** The underlying UUID, for persistence and the API. */
    def value: UUID = id

  given CanEqual[OrderId, OrderId] = CanEqual.derived

/** Refined constraint for a non-empty order number. */
type OrderNumber = DescribedAs[Not[Empty], "Il numero d'ordine non può essere vuoto"]

/**
 * Shared business data carried by all active order states.
 *
 * @param id
 *   Stable order identifier.
 * @param number
 *   External order number.
 * @param customerId
 *   Customer that owns the order.
 * @param creationDate
 *   Timestamp when the order was created.
 * @param deliveryDate
 *   Expected or requested delivery date used as the baseline for delay decisions.
 * @param priority
 *   Order priority.
 * @param setOfManufacturing
 *   Non-empty list of scheduled manufacturings associated with the order.
 * @param description
 *   Optional free-text description of the order.
 * @param dependencies
 *   Dependency graph between the scheduled manufacturings of the order.
 */
final case class OrderData(
    id: OrderId,
    number: String :| OrderNumber,
    customerId: CustomerId,
    creationDate: ZonedDateTime,
    deliveryDate: ZonedDateTime,
    priority: OrderPriority,
    setOfManufacturing: NonEmptyList[ScheduledManufacturing],
    description: Option[String] = None,
    dependencies: OrderDependencies = OrderDependencies.empty,
):
  /** What the materials of every manufacturing cost the customer. */
  def materialsCost: Amount = Amount.sum(setOfManufacturing.toList.map(_.info.materialsCost))

  /** Whether every manufacturing of the order is completed. */
  def allManufacturingsCompleted: Boolean = setOfManufacturing.forall(_.status == ManufacturingStatus.Completed)

  /** Closes every manufacturing (and every task) still open at `at`: see [[ScheduledManufacturing.closeAt]]. */
  def closeAllWork(at: ZonedDateTime): OrderData = this.focus(_.setOfManufacturing).modify(_.map(_.closeAt(at)))

  /** Sets (or clears) the order description. */
  def withDescription(newDescription: Option[String]): OrderData =
    this.focus(_.description).replace(newDescription)

  /** Replaces the manufacturing dependency graph. */
  def withDependencies(newDependencies: OrderDependencies): OrderData =
    this.focus(_.dependencies).replace(newDependencies)

  /** Appends a manufacturing to the order. */
  def addManufacturing(manufacturing: ScheduledManufacturing): OrderData =
    this.focus(_.setOfManufacturing).modify(_.append(manufacturing))

  /** Replaces the manufacturing sharing the given manufacturing's id in place, leaving the list unchanged if none matches. */
  def replaceManufacturing(manufacturing: ScheduledManufacturing): OrderData =
    this.focus(_.setOfManufacturing).modify(_.map(existing => if existing.info.id == manufacturing.info.id then manufacturing else existing))

  /** Removes a manufacturing (and its dependency edges) when at least one manufacturing remains afterwards. */
  def removeManufacturing(manufacturingId: ScheduledManufacturingId): OrderData =
    this.setOfManufacturing.filterNot(_.info.id == manufacturingId) match
      case Nil => this
      case head :: tail =>
        this
          .focus(_.setOfManufacturing)
          .replace(NonEmptyList(head, tail))
          .focus(_.dependencies)
          .modify(_.removeManufacturing(manufacturingId))
end OrderData
