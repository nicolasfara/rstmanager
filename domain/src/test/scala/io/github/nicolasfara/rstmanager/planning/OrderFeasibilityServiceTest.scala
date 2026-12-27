package io.github.nicolasfara.rstmanager.planning

import java.util.UUID

import io.github.nicolasfara.rstmanager.customer.domain.CustomerId
import io.github.nicolasfara.rstmanager.hr.domain.*
import io.github.nicolasfara.rstmanager.hr.domain.calendar.CompanyCalendar
import io.github.nicolasfara.rstmanager.planning.OrderFeasibilityService.FeasibilityResult
import io.github.nicolasfara.rstmanager.time.JodaInterop.*
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.{ ManufacturingCode, ManufacturingDependencies }
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.{
  ScheduledManufacturing,
  ScheduledManufacturingId,
  ScheduledManufacturingInfo,
}
import io.github.nicolasfara.rstmanager.work.domain.order.{ OrderData, OrderId, OrderNumber, OrderPriority }
import io.github.nicolasfara.rstmanager.work.domain.order.Order.InProgressOrder
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTask.PendingTask
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTaskId

import cats.data.NonEmptyList
import com.github.nscala_time.time.Imports.{ DateTime, DateTimeZone }
import io.github.iltotore.iron.*
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class OrderFeasibilityServiceTest extends AnyFlatSpecLike:
  private val monday: DateTime = DateTime.parse("2026-06-15")
  private def weekday(offset: Int): DateTime = monday.plusDays(offset).nn
  private val tuesday = weekday(1)
  private val wednesday = weekday(2)
  private val thursday = weekday(3)
  private val friday = weekday(4)

  private val employeeA: EmployeeId = EmployeeId(UUID.fromString("00000000-0000-0000-0000-0000000000a1").nn)

  // One full-time employee: 8 hours on each working day.
  private val workforce: List[Employee] = List(
    Employee(
      employeeA,
      EmployeeInfo("Mario".refineUnsafe[Name], "Rossi".refineUnsafe[Surname]),
      Contract.FullTime(monday.calendarDay.minusYears(1)),
      BudgetHours(WeeklyHours.applyUnsafe(40), Nil),
    ),
  )

  // Scenarios are expressed in whole hours; the domain stores minutes, so hour figures are scaled by 60.
  private def order(
      id: OrderId,
      hours: Int,
      deadline: DateTime,
      priority: OrderPriority,
      manufacturingCompletion: Option[DateTime],
  ): InProgressOrder =
    val manufacturing = ScheduledManufacturing.NotStartedManufacturing(
      ScheduledManufacturingInfo(
        ScheduledManufacturingId(UUID.randomUUID().nn),
        "MFG-1".refineUnsafe[ManufacturingCode],
        manufacturingCompletion.getOrElse(deadline),
        NonEmptyList.one(PendingTask(ScheduledTaskId(UUID.randomUUID().nn), TaskId(UUID.randomUUID().nn), TaskDuration.applyUnsafe(hours * 60))),
        ManufacturingDependencies(),
      ),
    )
    InProgressOrder(
      OrderData(
        id,
        s"ORD-${id.toString.take(4)}".refineUnsafe[OrderNumber],
        CustomerId(UUID.randomUUID().nn),
        monday.minusDays(7).nn,
        deadline.plusDays(5).nn,
        priority,
        NonEmptyList.one(manufacturing),
      ),
      deadline,
    )
  end order

  private def existing(hours: Int, deadline: DateTime): InProgressOrder =
    order(OrderId(UUID.randomUUID().nn), hours, deadline, OrderPriority.Normal, None)

  private def candidate(hours: Int, deadline: DateTime): InProgressOrder =
    order(OrderFeasibilityService.candidateId, hours, deadline, OrderPriority.Normal, None)

  // Existing orders due on Tuesday (16 h) and Wednesday (8 h); the first deadline tried (Wednesday) still delays one of them.
  private def crowded: List[InProgressOrder] = List(existing(16, tuesday), existing(8, wednesday))

  private def check(open: List[InProgressOrder], target: InProgressOrder): FeasibilityResult = checkWith(open, target, workforce)

  private def checkWith(open: List[InProgressOrder], target: InProgressOrder, employees: List[Employee]): FeasibilityResult =
    OrderFeasibilityService.check(monday, open, employees, CompanyCalendar.empty, target)

  "OrderFeasibilityService" should "report no delay when the order fits before its deadline" in:
    val result = check(Nil, candidate(8, wednesday))

    result.plannedCompletion shouldEqual Some(monday)
    result.late shouldBe false
    result.hasDelay shouldBe false
    result.suggestedDeadline shouldBe None

  it should "flag a late order and suggest the earliest deadline it can meet" in:
    val result = check(Nil, candidate(24, monday))

    result.plannedCompletion shouldEqual Some(wednesday)
    result.late shouldBe true
    result.suggestedDeadline shouldEqual Some(wednesday)
    check(Nil, candidate(24, wednesday)).hasDelay shouldBe false

  it should "report existing orders an urgent order delays, without a deadline that could avoid it" in:
    val other = existing(8, monday)
    val result = check(List(other), order(OrderFeasibilityService.candidateId, 8, friday, OrderPriority.Urgent, None))

    result.late shouldBe false
    result.inducedDelays.map(_.orderId) shouldEqual List(other.data.id)
    result.inducedDelays.flatMap(_.plannedCompletion) shouldEqual List(tuesday)
    result.hasDelay shouldBe true
    result.suggestedDeadline shouldBe None

  it should "suggest a deadline that plans the order after the existing ones it would delay" in:
    val other = existing(16, tuesday)
    val result = check(List(other), candidate(8, monday))

    // Planned first by its earlier deadline, the candidate pushes the existing order to Wednesday.
    result.late shouldBe false
    result.inducedDelays.map(_.orderId) shouldEqual List(other.data.id)
    result.suggestedDeadline shouldEqual Some(wednesday)
    check(List(other), candidate(8, wednesday)).hasDelay shouldBe false

  it should "not count orders that are already late without the candidate" in:
    val alreadyLate = existing(16, monday)
    val result = check(List(alreadyLate), candidate(8, friday))

    result.inducedDelays shouldBe empty
    result.hasDelay shouldBe false

  it should "report an order that cannot be planned with the known workforce" in:
    val result = checkWith(Nil, candidate(8, friday), Nil)

    result.plannedCompletion shouldBe None
    result.unplannedReasons should not be empty
    result.hasDelay shouldBe true
    result.suggestedDeadline shouldBe None

  it should "report manufacturings late on their own completion date" in:
    val result = check(Nil, order(OrderFeasibilityService.candidateId, 16, friday, OrderPriority.Normal, Some(monday)))

    result.late shouldBe false
    result.lateManufacturings.map(late => (late.completionDate, late.plannedCompletion)) shouldEqual List((monday, tuesday))
    result.hasDelay shouldBe true
    result.suggestedDeadline shouldBe None

  it should "not suggest a deadline when a manufacturing with its own date stays late" in:
    // Due on Tuesday on its own (not on the deadline day), it keeps that date whatever deadline is tried, and ends on Wednesday.
    val result = check(Nil, order(OrderFeasibilityService.candidateId, 24, monday, OrderPriority.Normal, Some(tuesday)))

    result.late shouldBe true
    result.lateManufacturings.map(_.completionDate) shouldEqual List(tuesday)
    result.suggestedDeadline shouldBe None

  it should "move the manufacturings due on the deadline day with the suggested deadline" in:
    // Explicitly due on the deadline day: indistinguishable from an inherited date, it follows the suggestion like the client does.
    val result = check(Nil, order(OrderFeasibilityService.candidateId, 24, monday, OrderPriority.Normal, Some(monday)))

    result.lateManufacturings.map(_.completionDate) shouldEqual List(monday)
    result.suggestedDeadline shouldEqual Some(wednesday)

  it should "verify the fallback deadline when the search runs out of steps" in:
    val result = OrderFeasibilityService.check(monday, crowded, workforce, CompanyCalendar.empty, candidate(8, monday), 0)

    result.inducedDelays should not be empty
    result.suggestedDeadline shouldEqual Some(thursday)
    check(crowded, candidate(8, thursday)).hasDelay shouldBe false

  it should "drop a fallback deadline that a run with it does not confirm" in:
    val target = order(OrderFeasibilityService.candidateId, 8, monday, OrderPriority.Normal, Some(monday.minusDays(1).nn))
    val result = OrderFeasibilityService.check(monday, crowded, workforce, CompanyCalendar.empty, target, 0)

    result.hasDelay shouldBe true
    result.suggestedDeadline shouldBe None

  it should "express the suggested deadline like the requested one, whatever the business zone" in:
    // The client sends calendar days at midnight UTC, the plan runs in the business zone: the suggestion goes back as the same kind of instant.
    val rome = DateTimeZone.forID("Europe/Rome")
    val utcMonday = DateTime.parse("2026-06-15T00:00:00.000Z")
    val now = monday.calendarDay.toJoda.toDateTimeAtStartOfDay(rome).nn
    val result = OrderFeasibilityService.check(now, Nil, workforce, CompanyCalendar.empty, candidate(24, utcMonday))

    result.late shouldBe true
    result.suggestedDeadline.map(_.toString) shouldEqual Some("2026-06-17T00:00:00.000Z")
    result.suggestedDeadline.map(deadline =>
      OrderFeasibilityService.check(now, Nil, workforce, CompanyCalendar.empty, candidate(24, deadline)).hasDelay,
    ) shouldEqual
      Some(false)
end OrderFeasibilityServiceTest
