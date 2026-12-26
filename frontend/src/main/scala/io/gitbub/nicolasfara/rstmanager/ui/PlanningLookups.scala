package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.gitbub.nicolasfara.rstmanager.api.Dtos.*

/**
 * Pure (DOM-free) lookups of the planning board, built in one pass from the loaded orders and the names of customers, catalog tasks and employees:
 * the slices of the plan only carry ids, and every card resolves them here.
 *
 * @param orders
 *   the orders by id
 * @param contexts
 *   each scheduled manufacturing (by id) with its order
 * @param customerNames
 *   the customer name of each order (by order id)
 * @param catalogNames
 *   the name of each catalog task (by catalog task id)
 * @param taskNames
 *   the catalog name of each scheduled task (by scheduled task id; the short id when the catalog does not know it)
 * @param tasks
 *   each scheduled task by id
 * @param employeeNames
 *   the name of each employee by id
 */
final case class PlanningLookups(
    orders: Map[UUID, OrderResponse],
    contexts: Map[UUID, PlanningLookups.ManufacturingContext],
    customerNames: Map[UUID, String],
    catalogNames: Map[UUID, String],
    taskNames: Map[UUID, String],
    tasks: Map[UUID, ScheduledTaskDto],
    employeeNames: Map[UUID, String],
):

  /** The order number of order `orderId`, or its short id while the order is not loaded. */
  def orderNumber(orderId: UUID): String = orders.get(orderId).fold(Formats.shortId(orderId))(_.number)

  /**
   * What a slice is filtered on (see [[PlanningFilter]]): its employee, its catalog task, its manufacturing code, and the texts the search box
   * matches (order number, manufacturing code and description, customer, task and employee names).
   */
  def keysOf(slice: ScheduledTaskSliceDto): PlanningFilter.Keys =
    val context = contexts.get(slice.manufacturingId)
    PlanningFilter.Keys(
      slice.candidateEmployee.employeeId.toString,
      tasks.get(slice.taskId).map(_.taskId.toString).getOrElse(""),
      context.fold("")(_.manufacturing.code),
      context.toList.flatMap(ctx => ctx.order.number :: ctx.manufacturing.code :: ctx.manufacturing.description.toList) ++
        customerNames.get(slice.orderId) ++ taskNames.get(slice.taskId) ++ employeeNames.get(slice.candidateEmployee.employeeId),
    )
end PlanningLookups

object PlanningLookups:

  /** A scheduled manufacturing with the order it belongs to. */
  final case class ManufacturingContext(order: OrderResponse, manufacturing: ManufacturingResponse)

  val empty: PlanningLookups = PlanningLookups(Map.empty, Map.empty, Map.empty, Map.empty, Map.empty, Map.empty, Map.empty)

  /**
   * The lookups of `orders`, with `customers` (customer id -> name), the catalog task names `catalogNames` and the `employees` names. An order whose
   * customer is not loaded has no customer name.
   */
  def build(
      orders: List[OrderResponse],
      customers: Map[UUID, String],
      catalogNames: Map[UUID, String],
      employees: Map[UUID, String],
  ): PlanningLookups =
    val manufacturings = orders.flatMap(order => order.manufacturings.map(manufacturing => ManufacturingContext(order, manufacturing)))
    val scheduled = manufacturings.flatMap(_.manufacturing.tasks)
    PlanningLookups(
      orders.map(order => order.id -> order).toMap,
      manufacturings.map(context => context.manufacturing.id -> context).toMap,
      orders.flatMap(order => customers.get(order.customerId).map(order.id -> _)).toMap,
      catalogNames,
      scheduled.map(task => task.id -> catalogNames.getOrElse(task.taskId, Formats.shortId(task.taskId))).toMap,
      scheduled.map(task => task.id -> task).toMap,
      employees,
    )
  end build
end PlanningLookups
