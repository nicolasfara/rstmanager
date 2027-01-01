package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.*

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import OrderDrafts.*

/** Unit tests of the copy of an order into a new draft. */
final class OrderCopySpec extends AnyFunSuite with Matchers:

  private def id(n: Int): UUID = UUID.fromString(f"00000000-0000-0000-0000-$n%012d").nn

  private val taskA = id(1)
  private val taskB = id(2)
  private val employee = id(3)
  private val customer = id(4)
  private val mfg1 = id(11)
  private val mfg2 = id(12)
  private val steel = id(21)
  private val oldPaint = id(22)

  private def keys(): () => Int =
    val counter = Iterator.from(1)
    () => counter.next()

  private val template = ManufacturingCatalogResponse(
    id(31),
    "CAP",
    "Cappottina",
    Some("Standard"),
    List(taskA, taskB),
    List(TaskResponse(taskA, "Taglio", None, 60, None), TaskResponse(taskB, "Cucitura", None, 30, None)),
    List(ManufacturingCatalogDependencyDto(taskB, List(taskA))),
    90,
    materials = List(CatalogMaterialResponse(steel, Some("ST"), Some("Acciaio"), Some("meter"), false, "1.500")),
  )

  private def task(n: Int, taskId: UUID, minutes: Int): ScheduledTaskDto =
    ScheduledTaskDto(id(n), taskId, "completed", minutes, Some(minutes), Some("2026-01-20T00:00:00.000Z"), Some(employee))

  private def line(materialId: UUID, code: String, archived: Boolean, quantity: String): MaterialLineResponse =
    MaterialLineResponse(materialId, Some(code), None, Some("meter"), archived, quantity, "9.0000", "27.00")

  /** ×2 of [[template]], completed. */
  private val fromTemplate = ManufacturingResponse(
    mfg1,
    "CAP",
    "2026-02-01T00:00:00.000Z",
    "completed",
    None,
    None,
    None,
    List(task(41, taskA, 120), task(42, taskB, 60)),
    List(TaskDependencyDto(taskB, List(taskA))),
    Some("Standard"),
    Some(employee),
    List(line(steel, "ST", false, "3.000")),
    quantity = 2,
  )

  private val edited = fromTemplate.copy(id = mfg2, tasks = List(task(43, taskA, 120), task(44, taskB, 75)))

  private val order = OrderResponse(
    id(50),
    "ORD-1",
    customer,
    "delivered",
    "urgent",
    "2026-01-01T00:00:00.000Z",
    "2026-02-10T00:00:00.000Z",
    Some("2026-02-05T00:00:00.000Z"),
    List(fromTemplate, edited),
    Some("Barca"),
    List(ManufacturingDependencyDto(mfg2, List(mfg1))),
  )

  private def copyOf(source: OrderResponse): OrderCopy.Draft = OrderCopy.of(source, "2027-01-01", List(template), keys())

  test("the header keeps customer, priority and description, and leaves the dates to fill in"):
    copyOf(order).header shouldBe HeaderState(customer.toString, "2027-01-01", "", "", false, "urgent", "Barca")

  test("a manufacturing identical to its template is copied as a catalog one whose materials follow ×N"):
    val copy = copyOf(order).manufacturings(0)
    copy.core.mode shouldBe "catalog"
    copy.core.catalogId shouldBe template.id.toString
    copy.core.quantity shouldBe "2"
    copy.core.completionDate shouldBe ""
    copy.core.employeeId shouldBe employee.toString
    copy.core.taskEmployees shouldBe Map(taskA.toString -> employee.toString, taskB.toString -> employee.toString)
    copy.tasks shouldBe Nil
    copy.materials.map(row => (row.materialId, row.quantity, row.unitPrice, row.perUnit)) shouldBe List((steel.toString, "3", "", Some("1.500")))

  test("an edited manufacturing is copied as a custom one with its own hours and task dependencies"):
    val copy = copyOf(order).manufacturings(1)
    copy.core.mode shouldBe "custom"
    copy.core.code shouldBe "CAP"
    copy.core.description shouldBe "Standard"
    copy.tasks shouldBe List(
      TaskState(taskA.toString, "2:00", Set.empty, employee.toString),
      TaskState(taskB.toString, "1:15", Set(taskA.toString), employee.toString),
    )
    copy.materials.flatMap(_.perUnit) shouldBe Nil

  test("a manufacturing whose template is gone is copied as a custom one"):
    OrderCopy.of(order, "2027-01-01", Nil, keys()).manufacturings.map(_.core.mode) shouldBe List("custom", "custom")

  test("the dependencies between manufacturings point to the copied ones"):
    val copies = copyOf(order).manufacturings
    val first = copies(0)
    val second = copies(1)
    first.core.dependsOn shouldBe Set.empty[String]
    second.core.dependsOn shouldBe Set(first.key.toString)

  test("archived and unknown materials are left out and reported"):
    val lines = List(
      line(steel, "ST", false, "3.000"),
      line(oldPaint, "PNT", true, "1.000"),
      line(id(23), "", false, "1.000").copy(internalCode = None),
    )
    val copy = copyOf(order.copy(manufacturings = List(fromTemplate.copy(materials = lines))))
    copy.manufacturings.flatMap(_.materials).map(_.materialId) shouldBe List(steel.toString)
    copy.omitted.map(_.manufacturing) shouldBe List("CAP", "CAP")
    OrderCopy.omittedText(copy.omitted).getOrElse("") should include("PNT (CAP)")
    OrderCopy.omittedText(Nil) shouldBe None

  test("only the hours matching the task catalog × N keep following the multiplier"):
    val state = TaskState(taskA.toString, "2:00", Set.empty, "")
    OrderCopy.durationEdited(state, 2, Some(60)) shouldBe false
    OrderCopy.durationEdited(state, 1, Some(60)) shouldBe true
    OrderCopy.durationEdited(state, 2, None) shouldBe true

  test("once the delivery date is set, the copy can be sent as new, not started work"):
    val copy = copyOf(order)
    val catalog: String => Option[ManufacturingCatalogResponse] = raw => Option.when(raw == template.id.toString)(template)
    val warehouse = MaterialDrafts.Context(List(MaterialDrafts.Material(steel, "ST", "", "meter", Some("10.0000"), false)), Map.empty)
    val header = copy.header.withDelivery("2027-03-01")
    OrderDrafts.validate(header, copy.manufacturings, catalog, warehouse) shouldBe Nil
    val sent = OrderDrafts.collectManufacturings(copy.manufacturings, header.workDeadline, catalog, warehouse, () => id(99)).getOrElse(Nil)
    sent.map(_.status) shouldBe List("not_started", "not_started")
    sent.map(_.tasks.map(_.expectedMinutes)) shouldBe List(List(120, 60), List(120, 75))
    sent.flatMap(_.tasks).map(t => (t.status, t.completedMinutes)).distinct shouldBe List(("pending", Some(0)))
    sent.flatMap(_.materials.getOrElse(Nil)).map(_.unitPrice) shouldBe List(None, None)
end OrderCopySpec
