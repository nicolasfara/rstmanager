package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.*

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the pure derivations of the inline order summary of the orders list. */
final class OrderSummaryPanelSpec extends AnyFunSuite with Matchers:

  private def uuid(n: Int): UUID = UUID.fromString(f"00000000-0000-0000-0000-$n%012d").nn

  private val m = ManufacturingResponse(
    uuid(1),
    "MFG-01",
    "2026-08-01T00:00:00.000Z",
    "in_progress",
    None,
    None,
    None,
    List(ScheduledTaskDto(uuid(2), uuid(3), "in_progress", 120, Some(30), None), ScheduledTaskDto(uuid(4), uuid(5), "pending", 60, None, None)),
    Nil,
    None,
  )

  test("the progress of a manufacturing sums its tasks"):
    OrderSummaryPanel.progressOf(m) shouldBe (30, 180)
    OrderSummaryPanel.progressOf(m.copy(tasks = Nil)) shouldBe (0, 0)

  test("a deadline is overdue only before today and while not completed"):
    OrderSummaryPanel.isOverdue(m, "2026-08-02") shouldBe true
    OrderSummaryPanel.isOverdue(m, "2026-08-01") shouldBe false
    OrderSummaryPanel.isOverdue(m.copy(status = "completed"), "2026-08-02") shouldBe false

  test("the name is the description, else the catalog name of the code"):
    OrderSummaryPanel.nameOf(m, Map("MFG-01" -> "Tenda")) shouldBe Some("Tenda")
    OrderSummaryPanel.nameOf(m.copy(description = Some(" Su misura ")), Map("MFG-01" -> "Tenda")) shouldBe Some("Su misura")
    OrderSummaryPanel.nameOf(m.copy(description = Some(" ")), Map.empty) shouldBe None

  test("the materials cost shows only above zero"):
    OrderSummaryPanel.hasMaterialsCost("0.00") shouldBe false
    OrderSummaryPanel.hasMaterialsCost("12.50") shouldBe true
    OrderSummaryPanel.hasMaterialsCost("x") shouldBe false

  test("progress percent is clamped and safe on a zero total"):
    Components.progressPercent(30, 180) shouldBe 16
    Components.progressPercent(300, 180) shouldBe 100
    Components.progressPercent(10, 0) shouldBe 0

  test("a manufacturing lists its first tasks, the others behind \"Mostra altri N task\""):
    OrderSummaryPanel.visibleTasks(List(1, 2, 3, 4), false) shouldBe ((List(1, 2, 3, 4), 0))
    OrderSummaryPanel.visibleTasks(List(1, 2, 3, 4, 5, 6), false) shouldBe ((List(1, 2, 3, 4), 2))
    OrderSummaryPanel.visibleTasks(List(1, 2, 3, 4, 5, 6), true) shouldBe ((List(1, 2, 3, 4, 5, 6), 0))
end OrderSummaryPanelSpec
