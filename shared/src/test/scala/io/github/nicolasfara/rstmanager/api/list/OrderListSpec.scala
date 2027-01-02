package io.github.nicolasfara.rstmanager.api.list

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.OrderResponse
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Direction, SortBy }

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the paged list of the orders. */
final class OrderListSpec extends AnyFunSuite with Matchers:
  private val rossi = UUID.fromString("00000000-0000-0000-0000-000000000a01").nn
  private val bianchi = UUID.fromString("00000000-0000-0000-0000-000000000a02").nn
  private val customers = Map(rossi -> "Mario Rossi", bianchi -> "Nautica Bianchi")

  private def order(n: Int, customer: UUID, status: String, priority: String): OrderResponse =
    OrderResponse(
      UUID.fromString(f"00000000-0000-0000-0000-$n%012d").nn,
      s"ORD-$n",
      customer,
      status,
      priority,
      "2026-06-14T09:00:00.000Z",
      "2026-06-22T17:00:00.000Z",
      None,
      Nil,
      None,
      Nil,
      "0.00",
    )

  private val orders = List(
    order(10, rossi, "completed", "normal"),
    order(9, bianchi, "in_progress", "normal"),
    order(1, rossi, "in_progress", "urgent"),
    order(2, rossi, "cancelled", "normal"),
  )

  private val everything = ListQuery(0, 25, "", None)

  private def numbers(statuses: List[String], query: ListQuery): List[String] = OrderList.page(orders, statuses, query, customers).items.map(_.number)

  private def sortedBy(column: String, direction: Direction): List[String] =
    numbers(Nil, everything.copy(sort = Some(SortBy(column, direction))))

  test("unsorted, the newest order comes first, whatever order the rows arrive in"):
    numbers(Nil, everything) shouldBe List("ORD-10", "ORD-9", "ORD-2", "ORD-1")
    OrderList.page(orders.reverse, Nil, everything, customers).items.map(_.number) shouldBe List("ORD-10", "ORD-9", "ORD-2", "ORD-1")

  test("the status filter and the search both apply, and the total counts what matches"):
    numbers(List("in_progress"), everything) shouldBe List("ORD-9", "ORD-1")
    val page = OrderList.page(orders, List("in_progress"), everything.copy(search = "ROSSI ord"), customers)
    page.items.map(_.number) shouldBe List("ORD-1")
    page.total shouldBe 1

  test("several statuses keep the orders in any of them"):
    numbers(List("completed", "cancelled"), everything) shouldBe List("ORD-10", "ORD-2")

  test("the sort applies before the cut, so pages follow one another"):
    val byNumber = ListQuery(0, 2, "", Some(SortBy(OrderList.Columns.number, Direction.Ascending)))
    numbers(Nil, byNumber) shouldBe List("ORD-1", "ORD-2")
    numbers(Nil, byNumber.copy(offset = 2)) shouldBe List("ORD-9", "ORD-10")

  test("the columns sort by customer name, lifecycle and urgency"):
    sortedBy(OrderList.Columns.customer, Direction.Descending).headOption shouldBe Some("ORD-9")
    sortedBy(OrderList.Columns.status, Direction.Ascending) shouldBe List("ORD-9", "ORD-1", "ORD-10", "ORD-2")
    sortedBy(OrderList.Columns.priority, Direction.Ascending).headOption shouldBe Some("ORD-1")

  test("the declared column keys are the ones that sort"):
    OrderList.columns(customers).keySet shouldBe OrderList.Columns.all

  test("the query writes its parameters"):
    ListQuery(50, 25, "rossi", Some(SortBy("number", Direction.Descending))).toParams shouldBe
      List("offset" -> Some("50"), "limit" -> Some("25"), "q" -> Some("rossi"), "sort" -> Some("number"), "desc" -> Some("true"))
end OrderListSpec
