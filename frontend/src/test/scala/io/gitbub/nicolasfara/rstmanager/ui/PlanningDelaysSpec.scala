package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.*

import io.gitbub.nicolasfara.rstmanager.Equality.given
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import PlanningDelays.*

/** Unit tests for the grouping by order of the planning delays. */
final class PlanningDelaysSpec extends AnyFunSuite with Matchers:

  private def id(n: Int): UUID = UUID.fromString(f"00000000-0000-0000-0000-$n%012d").nn

  private def day(d: Int): String = f"2026-12-$d%02dT00:00:00Z"

  private def manufacturing(n: Int, code: String): ManufacturingResponse =
    ManufacturingResponse(id(n), code, day(10), "in_progress", None, None, None, Nil, Nil, Some(s"Descrizione $code"))

  private def order(n: Int, manufacturings: List[ManufacturingResponse]): OrderResponse =
    OrderResponse(id(n), s"ORD-$n", id(900), "in_progress", "normal", day(1), day(20), Some(day(20)), manufacturings, None, Nil)

  private val orders = Map(
    id(1) -> order(1, List(manufacturing(11, "M-11"))),
    id(2) -> order(2, List(manufacturing(21, "M-21"), manufacturing(22, "M-22"))),
    id(3) -> order(3, List(manufacturing(31, "M-31"))),
  )

  /** Manufacturing `m` of order `o`, estimated `slip` days past its deadline (the 10th). */
  private def lateManufacturing(o: Int, m: Int, slip: Int) = DelayedManufacturingDto(id(o), id(m), day(10), day(10 + slip))

  test("late manufacturings are grouped under their order, most slipping first"):
    val result = groups(Nil, List(lateManufacturing(2, 21, 1), lateManufacturing(2, 22, 5)), orders)
    result.map(_.orderId) shouldBe List(id(2))
    result.head.manufacturings.map(_.delay.manufacturingId) shouldBe List(id(22), id(21))
    result.head.manufacturings.flatMap(_.manufacturing.map(_.code)) shouldBe List("M-22", "M-21")
    result.head.orderDelay shouldBe None

  test("an order with only late manufacturings still gets a group"):
    groups(Nil, List(lateManufacturing(3, 31, 2)), orders).map(_.orderId) shouldBe List(id(3))

  test("orders with their own delay come first, then by largest slip"):
    val orderDelay = DelayedOrderDto(id(1), day(10), day(11))
    val result = groups(List(orderDelay), List(lateManufacturing(2, 21, 9), lateManufacturing(3, 31, 3), lateManufacturing(1, 11, 1)), orders)
    result.map(_.orderId) shouldBe List(id(1), id(2), id(3))
    result.head.orderDelay.map(_.orderId) shouldBe Some(id(1))
    result.head.slipDays shouldBe 1

  test("an order not loaded keeps its group without data"):
    val result = groups(Nil, List(lateManufacturing(7, 71, 2)), orders)
    result.head.order shouldBe None
    result.head.manufacturings.head.manufacturing shouldBe None

  test("the search fields include the order and the late manufacturings"):
    val group = groups(Nil, List(lateManufacturing(2, 22, 1)), orders).head
    PlanningDelays.searchFields(group, Some("Mario Rossi")) should contain allOf ("ORD-2", "Mario Rossi", "M-22", "Descrizione M-22")
end PlanningDelaysSpec
