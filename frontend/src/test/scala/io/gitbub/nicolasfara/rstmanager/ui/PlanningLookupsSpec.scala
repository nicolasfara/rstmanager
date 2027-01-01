package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.*

import io.gitbub.nicolasfara.rstmanager.Equality.given
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the lookups the planning board resolves the ids of its slices with. */
final class PlanningLookupsSpec extends AnyFunSuite with Matchers:

  private def id(n: Int): UUID = UUID.fromString(f"00000000-0000-0000-0000-$n%012d").nn

  private val customer = id(900)
  private val employee = id(500)
  private val catalogTask = id(300)
  private val unknownCatalogTask = id(301)

  private val scheduled = ScheduledTaskDto(id(31), catalogTask, "pending", 120, Some(30), None)
  private val orphan = ScheduledTaskDto(id(32), unknownCatalogTask, "pending", 60, None, None)
  private val manufacturing =
    ManufacturingResponse(id(20), "CAP-01", "2026-12-20", "in_progress", None, None, None, List(scheduled, orphan), Nil, Some("Capottina blu"))
  private val order =
    OrderResponse(id(10), "ORD-42", customer, "in_progress", "normal", "2026-12-01", "2026-12-24", None, List(manufacturing), None, Nil)

  private val lookups = PlanningLookups.build(
    List(order),
    Map(customer -> "Mario Rossi"),
    Map(catalogTask -> "Cucitura"),
    Map(employee -> "Anna Bianchi"),
  )

  test("every manufacturing is resolved with its order, every order with its customer"):
    lookups.contexts.get(id(20)).map(_.order.number) shouldBe Some("ORD-42")
    lookups.contexts.get(id(20)).map(_.manufacturing.code) shouldBe Some("CAP-01")
    lookups.customerNames.get(id(10)) shouldBe Some("Mario Rossi")
    lookups.orders.keySet shouldBe Set(id(10))

  test("a scheduled task is named after its catalog task, or by its short id when the catalog does not know it"):
    lookups.taskNames.get(id(31)) shouldBe Some("Cucitura")
    lookups.taskNames.get(id(32)) shouldBe Some(Formats.shortId(unknownCatalogTask))
    lookups.tasks.get(id(31)).map(_.expectedMinutes) shouldBe Some(120)

  test("an order not loaded is shown by its short id"):
    lookups.orderNumber(id(10)) shouldBe "ORD-42"
    lookups.orderNumber(id(11)) shouldBe Formats.shortId(id(11))

  test("a slice is filtered on its employee, catalog task, manufacturing code and the texts around it"):
    val slice = ScheduledTaskSliceDto(id(10), id(20), id(31), "2026-12-10", CandidateEmployeeDto(employee, 8, 60), 90)
    val keys = lookups.keysOf(slice)
    keys.employeeId shouldBe employee.toString
    keys.taskId shouldBe catalogTask.toString
    keys.manufacturingCode shouldBe "CAP-01"
    keys.searchText shouldBe List("ORD-42", "CAP-01", "Capottina blu", "Mario Rossi", "Cucitura", "Anna Bianchi")

  test("a slice of an unknown manufacturing still keeps its employee"):
    val keys = PlanningLookups.empty.keysOf(ScheduledTaskSliceDto(id(1), id(2), id(3), "2026-12-10", CandidateEmployeeDto(employee, 8, 60), 0))
    keys.employeeId shouldBe employee.toString
    keys.taskId shouldBe ""
    keys.manufacturingCode shouldBe ""
    keys.searchText shouldBe Nil
end PlanningLookupsSpec
