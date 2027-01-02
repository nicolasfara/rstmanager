package io.github.nicolasfara.rstmanager.api.list

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.{ CustomerResponse, OrderResponse }
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Column, Direction, SortBy }

/** The paged list of the orders: its status filter, its sortable columns and its search fields. */
object OrderList:

  /** The query parameter of the status filter; repeated, it keeps the orders in any of the statuses. */
  val statusParam: String = "status"

  /** Every order status, in lifecycle order. */
  val statuses: List[String] = List("in_progress", "suspended", "completed", "delivered", "cancelled")

  /** The statuses of the orders still being worked on. */
  val openStatuses: List[String] = List("in_progress", "suspended")

  /** The keys of the sortable columns. */
  object Columns:
    val number: String = "number"
    val customer: String = "customer"
    val status: String = "status"
    val priority: String = "priority"
    val delivery: String = "delivery"
    val manufacturings: String = "manufacturings"

    val all: Set[String] = Set(number, customer, status, priority, delivery, manufacturings)

  private val newestFirst: Option[SortBy] = Some(SortBy(Columns.number, Direction.Descending))

  private val statusRank: Map[String, Int] = statuses.zipWithIndex.toMap

  /** The name a customer is listed and searched by: the business name when there is one, else "Nome Cognome". */
  def customerName(c: CustomerResponse): String = c.businessName.getOrElse(s"${c.name} ${c.surname}")

  /** The sortable columns; `customers` resolves the customer of an order to its name. Statuses follow the lifecycle, urgent orders come first. */
  def columns(customers: Map[UUID, String]): Map[String, Column[OrderResponse]] =
    Map(
      Columns.number -> Column.text(_.number),
      Columns.customer -> Column.optionalText(o => customers.get(o.customerId)),
      Columns.status -> Column.by(o => statusRank.getOrElse(o.status, statusRank.size)),
      Columns.priority -> Column.by(o => if o.priority == "urgent" then 0 else 1),
      Columns.delivery -> Column.text(_.deliveryDate),
      Columns.manufacturings -> Column.by(_.manufacturings.size),
    )

  /**
   * The page of `orders` with one of the `wanted` statuses (any when empty) that `query` asks for. Unsorted, and among the ties of a sort, the
   * highest number comes first: the ids of the orders are kept in a set, so they have no order of their own to cut pages from, and a new order shows
   * on the first page.
   */
  def page(orders: List[OrderResponse], wanted: List[String], query: ListQuery, customers: Map[UUID, String]): Page[OrderResponse] =
    query.run(
      Sorting
        .sort(orders.filter(order => wanted.isEmpty || wanted.contains(order.status)), newestFirst, Map(Columns.number -> Column.text(_.number))),
      order => ListSearch.order(order, customers.get(order.customerId)),
      columns(customers),
    )
end OrderList
