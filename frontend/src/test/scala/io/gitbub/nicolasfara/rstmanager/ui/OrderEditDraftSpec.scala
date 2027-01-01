package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.*

import io.gitbub.nicolasfara.rstmanager.Equality.given
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import OrderEditDraft.*

/** Unit tests for the pure draft of the "Modifica ordine" page: rebase (B1), changes, issues (B2) and effects. */
final class OrderEditDraftSpec extends AnyFunSuite with Matchers:

  private given CanEqual[AddTaskRequest, AddTaskRequest] = CanEqual.derived

  private def uuid(n: Int): UUID = UUID.fromString(f"00000000-0000-0000-0000-$n%012d").nn

  private val orderId = uuid(1)
  private val mfgA = uuid(10)
  private val mfgB = uuid(11)
  private val taskA1 = uuid(20)
  private val taskA2 = uuid(21)
  private val taskB1 = uuid(22)
  private val cutting = uuid(30)
  private val sewing = uuid(31)
  private val material = uuid(40)

  private def keys(): () => Int =
    val counter = Iterator.from(1)
    () => counter.next()

  private val names: UUID => String = id => if id == cutting then "Taglio" else if id == sewing then "Cucitura" else "?"

  private def task(id: UUID, template: UUID, expected: Int, completed: Int): ScheduledTaskDto =
    ScheduledTaskDto(id, template, "pending", expected, Some(completed), None)

  private val line = MaterialLineResponse(material, Some("TES-001"), Some("Tessuto"), Some("linear_meters"), false, "2.000", "10.0000", "20.00")

  private val mA = ManufacturingResponse(
    mfgA,
    "MFG-01",
    "2026-08-01T00:00:00.000Z",
    "not_started",
    None,
    None,
    None,
    List(task(taskA1, cutting, 60, 0), task(taskA2, sewing, 120, 30)),
    List(TaskDependencyDto(sewing, List(cutting))),
    None,
    None,
    List(line),
    "20.00",
  )

  private val mB = ManufacturingResponse(
    mfgB,
    "MFG-02",
    "2026-08-02T00:00:00.000Z",
    "in_progress",
    None,
    None,
    None,
    List(task(taskB1, cutting, 90, 0)),
    Nil,
    Some("Seconda"),
  )

  private val order = OrderResponse(
    orderId,
    "ORD-2026-014",
    uuid(2),
    "in_progress",
    "normal",
    "2026-07-01T00:00:00.000Z",
    "2026-08-10T00:00:00.000Z",
    Some("2026-08-05T00:00:00.000Z"),
    List(mA, mB),
    Some("Descrizione"),
    List(ManufacturingDependencyDto(mfgB, List(mfgA))),
  )

  private val contexts: UUID => MaterialDrafts.Context = _ => MaterialDrafts.Context.of(Nil, List(line))

  private def withPriority(draft: Draft, priority: String): Draft = updateHeader(draft)(_.copy(priority = priority))

  test("a fresh draft has no changes, no issues and no effects"):
    val draft = fromOrder(order, keys())
    changes(draft, names) shouldBe Nil
    isDirty(draft) shouldBe false
    issues(draft, names, contexts) shouldBe Nil
    effects(draft, contexts) shouldBe Nil
    draft.header shouldBe HeaderValues("normal", "2026-08-05", "Descrizione", "2026-08-10")
    draft.mfgs.find(_.id == mfgB).map(_.current.dependsOn) shouldBe Some(Set(mfgA.toString))

  test("changes are labelled by section, manufacturing code and task name"):
    val edited = updateTask(updateMfg(withPriority(fromOrder(order, keys()), "urgent"), mfgB)(_.copy(status = "paused")), mfgA, taskA2)(
      _.copy(completed = "1:00"),
    )
    changes(edited, names).map(_.label) shouldBe List("Testata: priorità", "MFG-01 · Cucitura: ore fatte", "MFG-02: stato")
    isMfgDirty(edited.mfgs.head) shouldBe true

  test("B1: a structural response keeps the unsaved edits and adds the new task"):
    val draft = withPriority(fromOrder(order, keys()), "urgent")
    val added = order.copy(manufacturings = List(mA.copy(tasks = mA.tasks :+ task(uuid(23), uuid(32), 30, 0)), mB))
    val rebased = rebase(draft, added, keys())
    rebased.header.priority shouldBe "urgent"
    changes(rebased, names).map(_.label) shouldBe List("Testata: priorità")
    rebased.mfgs.head.tasks.map(_.id) shouldBe List(taskA1, taskA2, uuid(23))

  test("rebase takes the server values of the untouched fields and drops vanished rows and dependencies"):
    val draft = updateTask(fromOrder(order, keys()), mfgA, taskA1)(_.copy(expected = "2:00"))
    // Meanwhile the workshop recorded hours on another task, and MFG-02 was removed.
    val server = order.copy(
      manufacturings = List(mA.copy(tasks = List(task(taskA1, cutting, 60, 0), task(taskA2, sewing, 120, 90)))),
      dependencies = Nil,
      description = Some("Nuova"),
    )
    val rebased = rebase(draft, server, keys())
    rebased.mfgs.map(_.id) shouldBe List(mfgA)
    rebased.header.description shouldBe "Nuova"
    rebased.mfgs.head.tasks.map(_.current.completed) shouldBe List("0:00", "1:30")
    rebased.mfgs.head.tasks.head.current.expected shouldBe "2:00"
    changes(rebased, names).map(_.label) shouldBe List("MFG-01 · Taglio: ore previste")

  test("rebase drops a dependency on a manufacturing that no longer exists"):
    val draft = updateMfg(fromOrder(order, keys()), mfgA)(_.copy(dependsOn = Set(mfgB.toString)))
    val rebased = rebase(draft, order.copy(manufacturings = List(mA), dependencies = Nil), keys())
    rebased.mfgs.head.current.dependsOn shouldBe Set.empty[String]

  test("partial failure: the saved changes leave the list, the failed ones stay"):
    val draft = updateMfg(withPriority(fromOrder(order, keys()), "urgent"), mfgB)(_.copy(description = "Cambiata"))
    // The order update succeeded, the manufacturing update did not.
    val rebased = rebase(draft, order.copy(priority = "urgent"), keys())
    changes(rebased, names).map(_.label) shouldBe List("MFG-02: descrizione")
    rebased.header.priority shouldBe "urgent"

  test("B2: an unreadable duration is an inline issue and is never sent silently"):
    val draft = updateTask(fromOrder(order, keys()), mfgA, taskA2)(_.copy(completed = "1.30"))
    val found = issues(draft, names, contexts)
    found.map(i => (i.field, i.message)) shouldBe List(EditField.Task(mfgA, taskA2, TaskPart.Completed) -> "Usa il formato h:mm (es. 1:35)")
    found.head.text shouldBe "MFG-01 · Cucitura, ore fatte: usa il formato h:mm (es. 1:35)"
    changes(draft, names).map(_.field) shouldBe List(EditField.Task(mfgA, taskA2, TaskPart.Completed))

  test("planned hours need at least one minute; blank hours and a cleared deadline are issues"):
    val draft = updateMfg(updateTask(fromOrder(order, keys()), mfgA, taskA1)(_.copy(expected = "0:00", completed = " ")), mfgB)(
      _.copy(deadline = ""),
    )
    issues(draft, names, contexts).map(_.message) shouldBe List(expectedTooLow, durationRequired, "Deadline obbligatoria")
    issues(updateHeader(fromOrder(order, keys()))(_.copy(deadline = "")), names, contexts).map(_.field) shouldBe
      List(EditField.Header(HeaderPart.Deadline))

  test("effects send only what changed, in order, materials last"):
    val draft0 = fromOrder(order, keys())
    val edited = updateMaterials(
      updateTask(updateMfg(withPriority(draft0, "urgent"), mfgA)(_.copy(deadline = "2026-08-03")), mfgA, taskA2)(_.copy(completed = "1:00")),
      mfgA,
    )(_.map(_.copy(quantity = "3")))
    val ops = effects(edited, contexts)
    ops.take(3) shouldBe List(
      EditOp.UpdateOrder(OrderUpdateRequest(Some("urgent"), None, None)),
      EditOp.UpdateMfg(mfgA, ManufacturingUpdateRequest(None, Some("2026-08-03T00:00:00.000Z"), None, None)),
      EditOp.UpdateTask(mfgA, taskA2, TaskProgressUpdateRequest(Some(60), None)),
    )
    ops.drop(3) match
      case List(EditOp.Materials(id, List(MaterialLineDto(materialId, _, None)))) =>
        id shouldBe mfgA
        materialId shouldBe material
      case other => fail(s"unexpected $other")

  test("a blank extra material row is not a change"):
    val draft = updateMaterials(fromOrder(order, keys()), mfgA)(_ :+ MaterialDrafts.Row.empty(99))
    isDirty(draft) shouldBe false

  test("dependency edits replace the whole graph"):
    val draft = updateTask(updateMfg(fromOrder(order, keys()), mfgA)(_.copy(dependsOn = Set(mfgB.toString))), mfgA, taskA2)(
      _.copy(dependsOn = Set.empty),
    )
    effects(draft, contexts) shouldBe List(
      EditOp.OrderDependencies(
        OrderDependenciesUpdateRequest(List(ManufacturingDependencyDto(mfgA, List(mfgB)), ManufacturingDependencyDto(mfgB, List(mfgA)))),
      ),
      EditOp.TaskDependencies(mfgA, TaskDependenciesUpdateRequest(Nil)),
    )

  test("the inline + Task row needs a new task and a duration of at least one minute"):
    val present = Set(cutting)
    newTaskIssues(OrderDrafts.TaskState("", "1:00", Set.empty, ""), present).map(_._2) shouldBe List("Seleziona un task")
    newTaskIssues(OrderDrafts.TaskState(cutting.toString, "1.30", Set.empty, ""), present).map(_._2) shouldBe
      List("Task già presente in questa lavorazione", durationFormat)
    newTaskIssues(OrderDrafts.TaskState(sewing.toString, "0:45", Set.empty, ""), present) shouldBe Nil
    addTaskRequest(OrderDrafts.TaskState(sewing.toString, "0:45", Set.empty, "")) shouldBe Some(AddTaskRequest(sewing, 45, Nil, None))

  test("the ×N of a saved manufacturing comes from the server and follows a rebase"):
    val tripled = order.copy(manufacturings = List(mA.copy(quantity = 3), mB))
    val draft = fromOrder(tripled, keys())
    draft.mfgs.map(_.quantity) shouldBe List(3, 1)
    draft.mfgs.map(_.current.quantity) shouldBe List("3", "1")
    val rebased = rebase(withPriority(draft, "urgent"), order.copy(manufacturings = List(mA.copy(quantity = 2), mB)), keys())
    rebased.mfgs.map(_.quantity) shouldBe List(2, 1)
    changes(rebased, names).map(_.label) shouldBe List("Testata: priorità")
    effects(fromOrder(tripled, keys()), contexts) shouldBe Nil

  test("rescaled minutes: × new / old, rounded half up, at least one minute (the server rule)"):
    rescaledMinutes(60, 2, 3) shouldBe 90
    rescaledMinutes(45, 2, 3) shouldBe 68 // 67.5
    rescaledMinutes(100, 3, 1) shouldBe 33
    rescaledMinutes(50, 3, 1) shouldBe 17
    rescaledMinutes(5, 2, 1) shouldBe 3 // 2.5
    rescaledMinutes(1, 3, 1) shouldBe 1 // 0.33, at least one minute
    rescaledMinutes(0, 3, 1) shouldBe 0 // nothing planned stays nothing
    rescaledMinutes(120, 1, 999) shouldBe 119880

  test("rescaled material quantities: the same rule on thousandths, 3 decimals"):
    rescaledQuantity("2.000", 1, 3, false) shouldBe Some("6.000")
    rescaledQuantity("2.500", 3, 1, false) shouldBe Some("0.833")
    rescaledQuantity("2.000", 3, 1, false) shouldBe Some("0.667")
    rescaledQuantity("1.000", 3, 2, false) shouldBe Some("0.667")
    rescaledQuantity("0.005", 2, 1, false) shouldBe Some("0.003") // 0.0025
    rescaledQuantity("0.001", 3, 1, false) shouldBe Some("0.001") // at least one thousandth
    rescaledQuantity("0.000", 3, 1, false) shouldBe Some("0.000")
    rescaledQuantity("abc", 2, 1, false) shouldBe None

  test("materials counted in whole units round up after the rescale"):
    isWholeUnit(Some("pieces")) shouldBe true
    isWholeUnit(Some("packs")) shouldBe true
    isWholeUnit(Some("linear_meters")) shouldBe false
    isWholeUnit(Some("kilograms")) shouldBe false
    isWholeUnit(None) shouldBe false
    rescaledQuantity("3.000", 2, 1, true) shouldBe Some("2.000") // 1.5 -> 2
    rescaledQuantity("4.000", 2, 1, true) shouldBe Some("2.000")
    rescaledQuantity("2.000", 3, 4, true) shouldBe Some("3.000") // 2.667 -> 3
    rescaledQuantity("1.000", 3, 1, true) shouldBe Some("1.000") // at least one unit
    rescaledQuantity("0.000", 3, 1, true) shouldBe Some("0.000")
    rescaledQuantity("2.500", 2, 1, false) shouldBe Some("1.250")

  test("the rescale preview rounds up the whole-unit materials"):
    val pieces = line.copy(unit = Some("pieces"), quantity = "3.000")
    val draft = setQuantity(fromOrder(order.copy(manufacturings = List(mA.copy(quantity = 2, materials = List(pieces)), mB)), keys()), mfgA, "1")
    rescalePreview(draft.mfgs.head, names).toList.flatMap(_.materials).map(item => (item.before, item.after)) shouldBe List(("3 pz", "2 pz"))

  test("a new ×N rescales the planned hours not typed by hand and is sent before them"):
    val draft = setQuantity(fromOrder(order, keys()), mfgA, "2")
    val row = draft.mfgs.head
    row.targetQuantity shouldBe Some(2)
    row.shownQuantity shouldBe 2
    row.tasks.map(_.current.expected) shouldBe List("2:00", "4:00")
    changes(draft, names).map(_.label) shouldBe List("MFG-01: quantità (×N)")
    effects(draft, contexts) shouldBe List(EditOp.UpdateMfg(mfgA, ManufacturingUpdateRequest(None, None, None, None, Some(2))))
    // A hand edit is sent as an absolute value after the rescale, and survives a further ×N change.
    val overridden = setQuantity(updateTask(draft, mfgA, taskA1)(_.copy(expected = "1:30")), mfgA, "3")
    overridden.mfgs.head.tasks.map(_.current.expected) shouldBe List("1:30", "6:00")
    effects(overridden, contexts) shouldBe List(
      EditOp.UpdateMfg(mfgA, ManufacturingUpdateRequest(None, None, None, None, Some(3))),
      EditOp.UpdateTask(mfgA, taskA1, TaskProgressUpdateRequest(None, Some(90))),
    )

  test("planned hours typed equal to the rescaled value stay typed on a further ×N change"):
    // 1:00 at ×1 -> ×2 shows 2:00; the user types 2:00 on purpose, then ×3: the typed value is kept, not moved to 3:00.
    val typed = setExpected(setQuantity(fromOrder(order, keys()), mfgA, "2"), mfgA, taskA1, "2:00")
    typed.mfgs.head.tasks.head.expectedEdited shouldBe true
    val tripled = setQuantity(typed, mfgA, "3")
    tripled.mfgs.head.tasks.map(_.current.expected) shouldBe List("2:00", "6:00")
    effects(tripled, contexts) shouldBe List(
      EditOp.UpdateMfg(mfgA, ManufacturingUpdateRequest(None, None, None, None, Some(3))),
      EditOp.UpdateTask(mfgA, taskA1, TaskProgressUpdateRequest(None, Some(120))),
    )
    // A structural response while the ×N is pending keeps the hand edit, even when the server holds the same hours.
    val sameHours = mA.copy(tasks = List(task(taskA1, cutting, 120, 0), task(taskA2, sewing, 120, 30)))
    val rebased = rebase(tripled, order.copy(manufacturings = List(sameHours, mB)), keys())
    rebased.mfgs.head.tasks.head.expectedEdited shouldBe true
    setQuantity(rebased, mfgA, "4").mfgs.head.tasks.head.current.expected shouldBe "2:00"

  test("a hand edit confirmed by the server with no ×N pending follows the ×N again"):
    val typed = updateTask(fromOrder(order, keys()), mfgA, taskA1)(_.copy(expected = "1:30"))
    val savedMfg = mA.copy(tasks = List(task(taskA1, cutting, 90, 0), task(taskA2, sewing, 120, 30)))
    val saved = rebase(typed, order.copy(manufacturings = List(savedMfg, mB)), keys())
    saved.mfgs.head.tasks.head.expectedEdited shouldBe false
    changes(saved, names) shouldBe Nil
    setQuantity(saved, mfgA, "2").mfgs.head.tasks.head.current.expected shouldBe "3:00"

  test("an invalid ×N is an issue and the untouched hours go back to the saved ones"):
    val draft = setQuantity(setQuantity(fromOrder(order, keys()), mfgA, "2"), mfgA, "0")
    draft.mfgs.head.tasks.map(_.current.expected) shouldBe List("1:00", "2:00")
    issues(draft, names, contexts).map(i => (i.field, i.message)) shouldBe List(EditField.Mfg(mfgA, MfgPart.Quantity) -> quantityInvalid)
    issues(setQuantity(fromOrder(order, keys()), mfgA, "1000"), names, contexts).map(_.message) shouldBe List(quantityInvalid)
    changes(setQuantity(draft, mfgA, "1"), names) shouldBe Nil

  test("after the ×N is saved the rescaled hours are the server ones: no change left"):
    val draft = updateTask(setQuantity(fromOrder(order, keys()), mfgA, "2"), mfgA, taskA2)(_.copy(expected = "5:00"))
    // Only the ×N was saved (the hand edit failed): the server rescaled both tasks.
    val saved = mA.copy(quantity = 2, tasks = List(task(taskA1, cutting, 120, 0), task(taskA2, sewing, 240, 30)))
    val rebased = rebase(draft, order.copy(manufacturings = List(saved, mB)), keys())
    rebased.mfgs.head.tasks.map(_.current.expected) shouldBe List("2:00", "5:00")
    changes(rebased, names).map(_.label) shouldBe List("MFG-01 · Cucitura: ore previste")

  test("a task added while the ×N is unsaved follows the rescale"):
    val draft = setQuantity(fromOrder(order, keys()), mfgA, "2")
    val added = order.copy(manufacturings = List(mA.copy(tasks = mA.tasks :+ task(uuid(23), uuid(32), 30, 0)), mB))
    val rebased = rebase(draft, added, keys())
    rebased.mfgs.head.tasks.map(_.current.expected) shouldBe List("2:00", "4:00", "1:00")
    changes(rebased, names).map(_.label) shouldBe List("MFG-01: quantità (×N)")

  test("the rescale preview groups the planned hours and the materials, and says which values are typed by hand"):
    val draft = setQuantity(fromOrder(order, keys()), mfgA, "3")
    val preview = rescalePreview(draft.mfgs.head, names).getOrElse(fail("no preview"))
    preview.hours shouldBe List(RescaleItem("Taglio", "1:00", "3:00", None), RescaleItem("Cucitura", "2:00", "6:00", None))
    preview.materials.map(item => (item.label, item.before.takeWhile(_ != ' '), item.after.takeWhile(_ != ' '))) shouldBe List(("TES-001", "2", "6"))
    preview.materialsTyped shouldBe false
    // Hours typed by hand are saved in place of the rescaled ones; edited lines are not rescaled.
    val typed = updateTask(draft, mfgA, taskA1)(_.copy(expected = "2:30"))
    rescalePreview(typed.mfgs.head, names).map(_.hours.head) shouldBe Some(RescaleItem("Taglio", "1:00", "3:00", Some("2:30")))
    val edited = updateMaterials(draft, mfgA)(_.map(_.copy(quantity = "5")))
    rescalePreview(edited.mfgs.head, names).map(p => (p.materials, p.materialsTyped)) shouldBe Some((Nil, true))
    rescalePreview(fromOrder(order, keys()).mfgs.head, names) shouldBe None

  test("the rescale preview warns about open tasks whose hours done exceed the new planned hours"):
    // Cucitura: 2:00 planned, 0:30 done; Taglio completed with 1:00 done.
    val worked = mA.copy(quantity = 4, tasks = List(task(taskA1, cutting, 60, 60).copy(status = "completed"), task(taskA2, sewing, 120, 90)))
    val draft = setQuantity(fromOrder(order.copy(manufacturings = List(worked, mB)), keys()), mfgA, "1")
    rescalePreview(draft.mfgs.head, names).map(_.overruns) shouldBe Some(List(Overrun("Cucitura", "1:30", "0:30")))

  test("provisional totals follow a new ×N: planned hours shown and materials rescaled at their price"):
    val draft = setQuantity(fromOrder(order, keys()), mfgA, "2")
    provisionalTotals(draft.mfgs.head) shouldBe Some(OrderDrafts.MfgTotals(2, 360, "40.00"))
    provisionalTotals(fromOrder(order, keys()).mfgs.head) shouldBe None
    val withCost = order.copy(materialsCost = "20.00")
    provisionalOrderTotals(setQuantity(fromOrder(withCost, keys()), mfgA, "2")) shouldBe Some((450, "40.00"))
    provisionalOrderTotals(fromOrder(withCost, keys())) shouldBe None

  test("the deadline shifts by as many days as the customer delivery moves"):
    // Delivery 10/08, deadline 05/08: five days of lead, kept.
    val later = setDelivery(fromOrder(order, keys()), "2026-08-20")
    later.header.deadline shouldBe "2026-08-15"
    deadlineMovedWithDelivery(later) shouldBe Some("2026-08-15")
    effects(later, contexts) shouldBe List(
      EditOp.UpdateOrder(OrderUpdateRequest(None, Some("2026-08-15T00:00:00.000Z"), None, Some("2026-08-20T00:00:00.000Z"))),
    )
    val earlier = setDelivery(later, "2026-07-31")
    earlier.header.deadline shouldBe "2026-07-26"
    // Back to the saved delivery: back to the saved deadline, nothing left to save.
    val back = setDelivery(earlier, "2026-08-10")
    back.header.deadline shouldBe "2026-08-05"
    deadlineMovedWithDelivery(back) shouldBe None
    changes(back, names) shouldBe Nil

  test("a deadline typed by hand no longer follows the delivery, until \"Usa proposta\""):
    val typed = setDeadline(fromOrder(order, keys()), "2026-08-07")
    val moved = setDelivery(typed, "2026-08-20")
    moved.header.deadline shouldBe "2026-08-07"
    deadlineMovedWithDelivery(moved) shouldBe None
    changes(moved, names).map(_.label) shouldBe List("Testata: deadline fine lavorazione", "Testata: consegna cliente")
    val proposed = useProposedDeadline(moved)
    proposed.header.deadline shouldBe "2026-08-15"
    setDelivery(proposed, "2026-08-25").header.deadline shouldBe "2026-08-20"

  test("clearing the delivery leaves the deadline; the next delivery shifts it from the last one"):
    val cleared = setDelivery(fromOrder(order, keys()), "")
    cleared.header.deadline shouldBe "2026-08-05"
    setDelivery(cleared, "2026-08-12").header.deadline shouldBe "2026-08-07"

  test("manufacturings with a deadline after a changed delivery are pointed out"):
    val draft = fromOrder(order, keys())
    mfgsAfterNewDelivery(draft) shouldBe Nil
    mfgsAfterNewDelivery(setDelivery(draft, "2026-08-01")) shouldBe List("MFG-02")
    mfgsAfterNewDelivery(setDelivery(draft, "2026-07-30")) shouldBe List("MFG-01", "MFG-02")
    mfgsAfterNewDelivery(setDelivery(draft, "")) shouldBe Nil
    isAfterDelivery("2026-08-02", "2026-08-01") shouldBe true
    isAfterDelivery("2026-08-01", "2026-08-01") shouldBe false
    isAfterDelivery("", "2026-08-01") shouldBe false

  test("a cleared customer delivery is an issue"):
    val draft = setDelivery(fromOrder(order, keys()), "")
    issues(draft, names, contexts).map(i => (i.field, i.message)) shouldBe List(EditField.Header(HeaderPart.Delivery) -> deliveryRequired)

  test("stock warnings count the edited lines of the open manufacturings and the new ones, never a completed one"):
    val completedB = mB.copy(status = "completed", materials = List(line.copy(quantity = "5.000")))
    val draft = updateMaterials(fromOrder(order.copy(manufacturings = List(mA, completedB)), keys()), mfgA)(_.map(_.copy(quantity = "3")))
    demandRows(draft).map(_.quantity) shouldBe List("3")
    val newRows = List(MaterialDrafts.Row(99, material.toString, "1,5", ""))
    val available = MaterialRequirementResponse(material, "TES-001", "Tessuto", "linear_meters", "4.000", "0.000", "4.000")
    stockWarnings(draft, newRows, List(available)).get(material).map(w => (w.required, w.missing)) shouldBe Some(("4.500", "0.500"))
    stockWarnings(draft, Nil, List(available)).isEmpty shouldBe true

  test("addedManufacturings finds the manufacturing a response added"):
    addedManufacturings(order.copy(manufacturings = List(mA)), order).map(_.id) shouldBe List(mfgB)
end OrderEditDraftSpec
