package io.github.nicolasfara.rstmanager.planning

import java.time.{ Instant, LocalTime, ZonedDateTime }
import java.util.UUID

import scala.concurrent.{ Await, Future }
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.duration.*

import io.github.nicolasfara.rstmanager.customer.domain.CustomerId
import io.github.nicolasfara.rstmanager.hr.domain.*
import io.github.nicolasfara.rstmanager.hr.domain.calendar.{ ClosureId, CompanyCalendar, CompanyClosure }
import io.github.nicolasfara.rstmanager.planning.Planning.CompletedPlanning
import io.github.nicolasfara.rstmanager.planning.PlanningService.{ Command, Notification }
import io.github.nicolasfara.rstmanager.planning.events.PlanningEvent
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.{ ManufacturingCode, ManufacturingDependencies }
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.{
  ScheduledManufacturing,
  ScheduledManufacturingId,
  ScheduledManufacturingInfo,
}
import io.github.nicolasfara.rstmanager.work.domain.order.*
import io.github.nicolasfara.rstmanager.work.domain.order.Order.InProgressOrder
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTask, ScheduledTaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTask.PendingTask

import cats.Id
import cats.data.NonEmptyList
import edomata.core.{ CommandMessage, EdomatonResult, RequestContext }
import edomata.syntax.all.*
import io.github.iltotore.iron.*
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class SchedulingServiceTest extends AnyFlatSpecLike:
  private val monday: ZonedDateTime = ZonedDateTime.parse("2026-06-15T00:00:00Z")
  private val tuesday: ZonedDateTime = monday.plusDays(1).nn
  private val wednesday: ZonedDateTime = monday.plusDays(2).nn
  private val friday: ZonedDateTime = monday.plusDays(4).nn

  private val employeeA: EmployeeId = EmployeeId(UUID.fromString("00000000-0000-0000-0000-0000000000a1").nn)
  private val employeeB: EmployeeId = EmployeeId(UUID.fromString("00000000-0000-0000-0000-0000000000b2").nn)
  private val orderId: OrderId = OrderId(UUID.fromString("00000000-0000-0000-0000-000000000002").nn)
  private val otherOrderId: OrderId = OrderId(UUID.fromString("00000000-0000-0000-0000-000000000003").nn)
  private val manufacturingId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000004").nn)

  private def employee(id: EmployeeId): Employee =
    employee(id, 40, Nil, Contract.FullTime(monday.toLocalDate.minusYears(1)))

  private def employee(id: EmployeeId, overrides: List[HoursOverride]): Employee =
    employee(id, 40, overrides, Contract.FullTime(monday.toLocalDate.minusYears(1)))

  private def employee(id: EmployeeId, contract: Contract): Employee =
    employee(id, 40, Nil, contract)

  private def employee(
      id: EmployeeId,
      weeklyHours: Int,
      overrides: List[HoursOverride],
      contract: Contract,
  ): Employee =
    Employee(
      id,
      EmployeeInfo("Mario".refineUnsafe[Name], "Rossi".refineUnsafe[Surname]),
      contract,
      BudgetHours(WeeklyHours.applyUnsafe(weeklyHours), overrides),
    )

  // Scenarios are expressed in whole hours; the domain stores minutes, so the hour figure is scaled by 60.
  private def pendingTask(templateId: TaskId, hours: Int): PendingTask =
    PendingTask(ScheduledTaskId(UUID.randomUUID().nn), templateId, TaskDuration.applyUnsafe(hours * 60))

  private def pendingTaskMinutes(templateId: TaskId, minutes: Int): PendingTask =
    PendingTask(ScheduledTaskId(UUID.randomUUID().nn), templateId, TaskDuration.applyUnsafe(minutes))

  private def manufacturing(
      id: ScheduledManufacturingId,
      completionDate: ZonedDateTime,
      tasks: NonEmptyList[ScheduledTask],
  ): ScheduledManufacturing =
    manufacturing(id, completionDate, tasks, ManufacturingDependencies())

  private def manufacturing(
      id: ScheduledManufacturingId,
      completionDate: ZonedDateTime,
      tasks: NonEmptyList[ScheduledTask],
      dependencies: ManufacturingDependencies,
  ): ScheduledManufacturing =
    ScheduledManufacturing.NotStartedManufacturing(
      ScheduledManufacturingInfo(
        id,
        "MFG-TEST".refineUnsafe[ManufacturingCode],
        completionDate,
        tasks,
        dependencies,
      ),
    )

  private def order(
      id: OrderId,
      deliveryDate: ZonedDateTime,
      manufacturings: NonEmptyList[ScheduledManufacturing],
  ): InProgressOrder =
    order(id, deliveryDate, manufacturings, OrderPriority.Normal)

  private def order(
      id: OrderId,
      deliveryDate: ZonedDateTime,
      manufacturings: NonEmptyList[ScheduledManufacturing],
      priority: OrderPriority,
  ): InProgressOrder =
    order(id, deliveryDate, deliveryDate, manufacturings, priority)

  private def order(
      id: OrderId,
      deliveryDate: ZonedDateTime,
      workDeadline: ZonedDateTime,
      manufacturings: NonEmptyList[ScheduledManufacturing],
      priority: OrderPriority,
  ): InProgressOrder =
    InProgressOrder(
      OrderData(
        id,
        s"ORD-$id".refineUnsafe[OrderNumber],
        CustomerId(UUID.randomUUID().nn),
        monday.minusDays(7).nn,
        deliveryDate,
        priority,
        manufacturings,
      ),
      workDeadline,
    )

  private def request(start: ZonedDateTime, orderIds: List[OrderId]): PlanningRequest =
    requestAt(start, monday, orderIds)

  private def requestAt(start: ZonedDateTime, requestedOn: ZonedDateTime, orderIds: List[OrderId]): PlanningRequest =
    PlanningRequest(
      PlanningRequestId(UUID.fromString("00000000-0000-0000-0000-000000000005").nn),
      start,
      PlanningTrigger.DailyPlanning,
      requestedOn,
      orderIds,
    )

  private def scheduleOrFail(
      planningRequest: PlanningRequest,
      orders: List[Order],
      employees: List[Employee],
  ): SchedulingOutcome =
    SchedulingService.computeSchedule(planningRequest, orders, employees, CompanyCalendar.empty)

  private def scheduleWith(
      calendar: CompanyCalendar,
      planningRequest: PlanningRequest,
      orders: List[Order],
      employees: List[Employee],
  ): SchedulingOutcome =
    SchedulingService.computeSchedule(planningRequest, orders, employees, calendar)

  private def period(first: ZonedDateTime, last: ZonedDateTime, reason: String): CompanyClosure =
    CompanyClosure
      .createPeriod(ClosureId(UUID.randomUUID().nn), first.toLocalDate, last.toLocalDate, reason)
      .fold(errors => fail(errors.toChain.toList.mkString), identity)

  private def annual(month: Int, day: Int, reason: String): CompanyClosure =
    CompanyClosure.createAnnual(ClosureId(UUID.randomUUID().nn), month, day, reason).fold(errors => fail(errors.toChain.toList.mkString), identity)

  "SchedulingService" should "schedule a task on a single day when the daily capacity suffices" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 6)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices.map(slice =>
      (slice.day, slice.candidateEmployee.assignedDuration.value / 60, slice.remainingDurationAfterSlice.value / 60),
    ) shouldEqual
      List((monday, 6, 0))
    outcome.delayedOrders shouldBe empty
    outcome.delayedManufacturings shouldBe empty

  it should "terminate and use the employee when the weekly budget exceeds what fits in a working week" in:
    // 125h/week is a valid `WeeklyHours` but more than 24h/day over five days: it used to make the capacity search loop forever.
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 6)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val overloaded = employee(employeeA, 125, Nil, Contract.FullTime(monday.toLocalDate.minusYears(1)))
    val computation =
      Future(SchedulingService.computeSchedule(request(monday, List(orderId)), List(theOrder), List(overloaded), CompanyCalendar.empty))

    Await.result(computation, 10.seconds).slices.map(slice => (slice.day, slice.candidateEmployee.assignedDuration.value / 60)) shouldEqual
      List((monday, 6))

  it should "split a task over consecutive days when it exceeds the daily capacity" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 20)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices.map(slice =>
      (slice.day, slice.candidateEmployee.assignedDuration.value / 60, slice.remainingDurationAfterSlice.value / 60),
    ) shouldEqual
      List((monday, 8, 12), (tuesday, 8, 4), (wednesday, 4, 0))

  it should "cap today's capacity to the hours remaining when planning is requested late in the day" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 6)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val requestedAt5pm = requestAt(monday, monday.`with`(LocalTime.of(17, 0)).nn, List(orderId))
    val outcome = scheduleOrFail(requestedAt5pm, List(theOrder), List(employee(employeeA)))

    outcome.slices.map(slice =>
      (slice.day, slice.candidateEmployee.assignedDuration.value / 60, slice.remainingDurationAfterSlice.value / 60),
    ) shouldEqual
      List((monday, 1, 5), (tuesday, 5, 0))

  it should "split a task with minute-level precision across days" in:
    // At 17:00 only 1h (60 min) of today's capacity is left; a 95-minute task spills 35 minutes onto the next day.
    val task = pendingTaskMinutes(TaskId(UUID.randomUUID().nn), 95)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val requestedAt5pm = requestAt(monday, monday.`with`(LocalTime.of(17, 0)).nn, List(orderId))
    val outcome = scheduleOrFail(requestedAt5pm, List(theOrder), List(employee(employeeA)))

    outcome.slices.map(slice => (slice.day, slice.candidateEmployee.assignedDuration.value, slice.remainingDurationAfterSlice.value)) shouldEqual
      List((monday, 60, 35), (tuesday, 35, 0))

  it should "not count the lunch break as time remaining when planning is requested during it" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 4)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val requestedDuringLunch = requestAt(monday, monday.`with`(LocalTime.of(13, 30)).nn, List(orderId))
    val outcome = scheduleOrFail(requestedDuringLunch, List(theOrder), List(employee(employeeA)))

    outcome.slices.map(slice => (slice.day, slice.candidateEmployee.assignedDuration.value / 60)) shouldEqual List((monday, 4))

  it should "move to the next production day when planning is requested after the workday ends" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 4)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val requestedAt7pm = requestAt(monday, monday.`with`(LocalTime.of(19, 0)).nn, List(orderId))
    val outcome = scheduleOrFail(requestedAt7pm, List(theOrder), List(employee(employeeA)))

    outcome.slices.map(_.day) shouldEqual List(tuesday)

  it should "assign a task to a single employee even when several could share it on the same day" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 12)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA), employee(employeeB)))

    outcome.slices.map(slice => (slice.day, slice.candidateEmployee.assignedDuration.value / 60)) shouldEqual List((monday, 8), (tuesday, 4))
    outcome.slices.map(_.candidateEmployee.employeeId).distinct should have size 1

  it should "give a task to the employee who completes it first" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val vacation = VacationOverride.createVacationOverride(monday.toLocalDate, monday.toLocalDate).toOption.getOrElse(fail("invalid vacation"))
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    // A is off on Monday: B can do the whole task on Monday, while A could only start on Tuesday.
    val outcome = scheduleOrFail(
      request(monday, List(orderId)),
      List(theOrder),
      List(employee(employeeA, overrides = List(vacation)), employee(employeeB)),
    )

    outcome.slices.map(slice => (slice.day, slice.candidateEmployee.employeeId)) shouldEqual List((monday, employeeB))

  it should "assign parallel tasks to different employees instead of sharing one task" in:
    val first = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val second = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.of(first, second))))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA), employee(employeeB)))

    val employeesByTask = outcome.slices.groupBy(_.taskId).view.mapValues(_.map(_.candidateEmployee.employeeId).toSet).toMap
    employeesByTask.values.foreach(_ should have size 1)
    employeesByTask.values.flatten.toSet shouldEqual Set(employeeA, employeeB)
    outcome.slices.map(_.day).distinct shouldEqual List(monday)

  it should "keep a task on the preferred employee across days rather than sharing it" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 12)
    val base = manufacturing(manufacturingId, friday, NonEmptyList.one(task))
    val withPreference = ScheduledManufacturing.NotStartedManufacturing(base.info.copy(preferredEmployeeId = Some(employeeB)))
    val theOrder = order(orderId, friday, NonEmptyList.one(withPreference))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA), employee(employeeB)))

    outcome.slices.map(slice => (slice.day, slice.candidateEmployee.employeeId)) shouldEqual List((monday, employeeB), (tuesday, employeeB))

  it should "schedule a dependent task starting the day after its prerequisite completes" in:
    val prerequisiteTemplate: TaskId = TaskId(UUID.randomUUID().nn)
    val dependentTemplate: TaskId = TaskId(UUID.randomUUID().nn)
    val prerequisite = pendingTask(prerequisiteTemplate, 8)
    val dependent = pendingTask(dependentTemplate, 4)
    val dependencies = ManufacturingDependencies().addTaskDependencies(dependentTemplate, Set(prerequisiteTemplate))
    val theOrder =
      order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.of(dependent, prerequisite), dependencies)))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA), employee(employeeB)))

    val sliceByTask = outcome.slices.groupBy(_.taskId)
    sliceByTask(prerequisite.id).map(_.day) shouldEqual List(monday)
    sliceByTask(dependent.id).map(_.day) shouldEqual List(tuesday)

  it should "skip Saturdays and Sundays" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 16)
    val nextMonday = monday.plusDays(7).nn
    val theOrder = order(orderId, nextMonday, NonEmptyList.one(manufacturing(manufacturingId, nextMonday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(friday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices.map(_.day) shouldEqual List(friday, nextMonday)

  it should "move work left from Friday to Monday when re-planned on Saturday" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 16)
    val saturday = friday.plusDays(1).nn
    val nextMonday = monday.plusDays(7).nn
    val theOrder = order(orderId, nextMonday, NonEmptyList.one(manufacturing(manufacturingId, nextMonday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(saturday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices.map(_.day) shouldEqual List(nextMonday, nextMonday.plusDays(1).nn)

  it should "skip employee vacation days" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val vacation = VacationOverride.createVacationOverride(monday.toLocalDate, monday.toLocalDate).toOption.getOrElse(fail("invalid vacation"))
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA, overrides = List(vacation))))

    outcome.slices.map(_.day) shouldEqual List(tuesday)

  it should "treat the last vacation day as a day off" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val vacation = VacationOverride.createVacationOverride(monday.toLocalDate, tuesday.toLocalDate).toOption.getOrElse(fail("invalid vacation"))
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA, overrides = List(vacation))))

    outcome.slices.map(_.day) shouldEqual List(wednesday)

  it should "skip company closure periods, both bounds included" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 16)
    val closure = period(monday, tuesday, "Inventario")
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleWith(CompanyCalendar(List(closure)), request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices.map(_.day) shouldEqual List(wednesday, monday.plusDays(3).nn)

  it should "jump over a long closure period in one step" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val reopening = monday.plusDays(70).nn
    val closure = period(monday, reopening.minusDays(1).nn, "Chiusura lunga")
    val theOrder = order(orderId, reopening, NonEmptyList.one(manufacturing(manufacturingId, reopening, NonEmptyList.one(task))))
    val outcome = scheduleWith(CompanyCalendar(List(closure)), request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices.map(_.day) shouldEqual List(reopening)

  it should "skip annual closures in every year" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 16)
    // 16/06 is the Tuesday of the planning week.
    val closure = annual(6, 16, "Patrono")
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleWith(CompanyCalendar(List(closure)), request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices.map(_.day) shouldEqual List(monday, wednesday)

  it should "let a closure win over a working-day override" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 2)
    val onMonday = WorkingDayOverride.createWorkingDayOverride(4, None, monday.toLocalDate).toOption.getOrElse(fail("invalid override"))
    val onTuesday = WorkingDayOverride.createWorkingDayOverride(4, None, tuesday.toLocalDate).toOption.getOrElse(fail("invalid override"))
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val closedMonday = CompanyCalendar(List(annual(6, 15, "Chiusura")))
    val contract = Contract.FullTime(monday.toLocalDate.minusYears(1))

    val overrideOnly = employee(employeeA, 0, List(onMonday), contract)
    val unplanned = scheduleWith(closedMonday, request(monday, List(orderId)), List(theOrder), List(overrideOnly))
    unplanned.slices shouldBe empty
    unplanned.unplannedOrders.map(_.orderId) shouldEqual List(orderId)

    val twoOverrides = employee(employeeA, 0, List(onMonday, onTuesday), contract)
    val planned = scheduleWith(closedMonday, request(monday, List(orderId)), List(theOrder), List(twoOverrides))
    planned.slices.map(_.day) shouldEqual List(tuesday)

  it should "plan only on the working days of the company calendar" in:
    val calendar = CompanyCalendar(List(period(tuesday, wednesday, "Ponte")))
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 24)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleWith(calendar, request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))
    outcome.slices.map(_.day) shouldEqual List(monday, monday.plusDays(3).nn, friday)

  it should "apply a working-day override whatever the time zone it was entered in" in:
    // Days entered in the UI arrive as UTC midnights, while planning days are midnights in the server zone: only the calendar day matters.
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 2)
    val enteredAsUtcMidnight = ZonedDateTime.parse("2026-06-15T00:00:00.000Z").toLocalDate
    val dayOverride = WorkingDayOverride.createWorkingDayOverride(2, None, enteredAsUtcMidnight).toOption.getOrElse(fail("invalid override"))
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val worker = employee(employeeA, 0, List(dayOverride), Contract.FullTime(monday.toLocalDate.minusYears(1)))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(worker))

    outcome.slices.map(slice => (slice.day, slice.candidateEmployee.assignedDuration.value / 60)) shouldEqual List((monday, 2))

  it should "report order and manufacturing delays when work overruns the expected dates" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 20)
    val theOrder = order(orderId, monday, NonEmptyList.one(manufacturing(manufacturingId, monday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.delayedManufacturings shouldEqual List(DelayedManufacturing(orderId, manufacturingId, monday, wednesday))
    outcome.delayedOrders shouldEqual List(DelayedOrder(orderId, monday, wednesday))

  it should "report order delays against the work deadline before the customer delivery date" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 20)
    val theOrder =
      order(orderId, friday, monday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))), OrderPriority.Normal)
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.delayedManufacturings shouldBe empty
    outcome.delayedOrders shouldEqual List(DelayedOrder(orderId, monday, wednesday))

  it should "give urgent orders precedence over normal orders" in:
    val urgentTask = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val normalTask = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val urgentManufacturingId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.randomUUID().nn)
    val urgent =
      order(orderId, friday, NonEmptyList.one(manufacturing(urgentManufacturingId, friday, NonEmptyList.one(urgentTask))), OrderPriority.Urgent)
    val normal = order(otherOrderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(normalTask))))
    val outcome = scheduleOrFail(request(monday, List(orderId, otherOrderId)), List(normal, urgent), List(employee(employeeA)))

    val sliceByOrder = outcome.slices.groupBy(_.orderId)
    sliceByOrder(orderId).map(_.day) shouldEqual List(monday)
    sliceByOrder(otherOrderId).map(_.day) shouldEqual List(tuesday)

  it should "keep planning after the former window would have ended" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 50)
    val nextTuesday = monday.plusDays(8).nn
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices.map(_.candidateEmployee.assignedDuration.value / 60).sum shouldEqual 50
    outcome.slices.last.day shouldEqual nextTuesday
    outcome.unplannedOrders shouldBe empty

  it should "return an unplanned order when no employee can provide future capacity" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), Nil)

    outcome.slices shouldBe empty
    outcome.unplannedOrders shouldEqual List(
      UnplannedOrder(orderId, NonEmptyList.one(UnplannedTask(manufacturingId, task.id, UnplannedReason.NoFutureCapacity(TaskDuration(8 * 60))))),
    )

  it should "count the end date of a fixed-term contract as a working day" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 16)
    val endsTuesday = Contract.FixedTerm(monday.toLocalDate.minusDays(1), tuesday.toLocalDate)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA, contract = endsTuesday)))

    outcome.slices.map(_.day) shouldEqual List(monday, tuesday)
    outcome.unplannedOrders shouldBe empty

  it should "plan higher-priority orders and mark later orders unplanned when fixed-term capacity runs out" in:
    val urgentTask = pendingTask(TaskId(UUID.randomUUID().nn), 16)
    val normalTask = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val urgentManufacturingId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.randomUUID().nn)
    // The contract's last day is Tuesday: two 8h days, enough for the urgent order only.
    val limitedContract = Contract.FixedTerm(monday.toLocalDate.minusDays(1), tuesday.toLocalDate)
    val urgent =
      order(orderId, friday, NonEmptyList.one(manufacturing(urgentManufacturingId, friday, NonEmptyList.one(urgentTask))), OrderPriority.Urgent)
    val normal = order(otherOrderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(normalTask))))
    val outcome =
      scheduleOrFail(request(monday, List(orderId, otherOrderId)), List(normal, urgent), List(employee(employeeA, contract = limitedContract)))

    outcome.slices.map(slice => (slice.orderId, slice.day, slice.candidateEmployee.assignedDuration.value / 60)) shouldEqual
      List((orderId, monday, 8), (orderId, tuesday, 8))
    outcome.unplannedOrders.map(_.orderId) shouldEqual List(otherOrderId)

  it should "discard partial slices when a later manufacturing makes the order unplanned" in:
    val validTask = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val firstTemplate: TaskId = TaskId(UUID.randomUUID().nn)
    val secondTemplate: TaskId = TaskId(UUID.randomUUID().nn)
    val cycleDependencies = ManufacturingDependencies()
      .addTaskDependencies(firstTemplate, Set(secondTemplate))
      .addTaskDependencies(secondTemplate, Set(firstTemplate))
    val cycleTasks = NonEmptyList.of(pendingTask(firstTemplate, 4), pendingTask(secondTemplate, 4))
    val firstManufacturing = manufacturing(ScheduledManufacturingId(UUID.randomUUID().nn), monday, NonEmptyList.one(validTask))
    val secondManufacturing = manufacturing(manufacturingId, friday, cycleTasks, cycleDependencies)
    val theOrder = order(orderId, friday, NonEmptyList.of(firstManufacturing, secondManufacturing))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices shouldBe empty
    outcome.unplannedOrders.map(_.orderId) shouldEqual List(orderId)

  it should "mark a manufacturing with a dependency cycle as unplanned" in:
    val firstTemplate: TaskId = TaskId(UUID.randomUUID().nn)
    val secondTemplate: TaskId = TaskId(UUID.randomUUID().nn)
    val dependencies = ManufacturingDependencies()
      .addTaskDependencies(firstTemplate, Set(secondTemplate))
      .addTaskDependencies(secondTemplate, Set(firstTemplate))
    val tasks = NonEmptyList.of(pendingTask(firstTemplate, 4), pendingTask(secondTemplate, 4))
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, tasks, dependencies)))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices shouldBe empty
    outcome.unplannedOrders.map(_.orderId) shouldEqual List(orderId)
    outcome.unplannedOrders.head.blockedTasks.head.reason match
      case UnplannedReason.DependencyCycle(cycle) =>
        cycle should contain allOf (firstTemplate, secondTemplate)
      case other => fail(s"Expected a dependency cycle reason, got: $other")

  it should "schedule a dependent manufacturing starting the day after its prerequisite completes" in:
    val prerequisiteId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.randomUUID().nn)
    val prerequisiteTask = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val dependentTask = pendingTask(TaskId(UUID.randomUUID().nn), 4)
    val prerequisite = manufacturing(prerequisiteId, friday, NonEmptyList.one(prerequisiteTask))
    // The dependent has the earliest completion date: without the dependency it would be planned first.
    val dependent = manufacturing(manufacturingId, monday, NonEmptyList.one(dependentTask))
    val base = order(orderId, friday, NonEmptyList.of(dependent, prerequisite))
    val dependencies = OrderDependencies.empty.addManufacturingDependencies(manufacturingId, Set(prerequisiteId))
    val theOrder = base.copy(data = base.data.withDependencies(dependencies))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    val sliceByManufacturing = outcome.slices.groupBy(_.manufacturingId)
    sliceByManufacturing(prerequisiteId).map(_.day) shouldEqual List(monday)
    sliceByManufacturing(manufacturingId).map(_.day) shouldEqual List(tuesday)

  it should "plan a manufacturing outside the dependency graph by its completion date, before a later-due dependent chain" in:
    val urgentId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.randomUUID().nn)
    val prerequisiteId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.randomUUID().nn)
    val later = monday.plusMonths(2).nn
    val urgent = manufacturing(urgentId, tuesday, NonEmptyList.one(pendingTask(TaskId(UUID.randomUUID().nn), 16)))
    val prerequisite = manufacturing(prerequisiteId, later, NonEmptyList.one(pendingTask(TaskId(UUID.randomUUID().nn), 24)))
    val dependent = manufacturing(manufacturingId, later, NonEmptyList.one(pendingTask(TaskId(UUID.randomUUID().nn), 16)))
    val base = order(orderId, later, NonEmptyList.of(prerequisite, dependent, urgent))
    val dependencies = OrderDependencies.empty.addManufacturingDependencies(manufacturingId, Set(prerequisiteId))
    val theOrder = base.copy(data = base.data.withDependencies(dependencies))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    val daysByManufacturing = outcome.slices.groupBy(_.manufacturingId).view.mapValues(_.map(_.day)).toMap
    daysByManufacturing(urgentId) shouldEqual List(monday, tuesday)
    daysByManufacturing(prerequisiteId) shouldEqual List(wednesday, monday.plusDays(3).nn, friday)
    daysByManufacturing(manufacturingId) shouldEqual List(monday.plusDays(7).nn, monday.plusDays(8).nn)
    outcome.delayedManufacturings shouldBe empty

  it should "treat dependencies on manufacturings without remaining work as already satisfied" in:
    val completedId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.randomUUID().nn)
    val completedTask = ScheduledTask.CompletedTask(
      ScheduledTaskId(UUID.randomUUID().nn),
      TaskId(UUID.randomUUID().nn),
      TaskDuration.applyUnsafe(8 * 60),
      TaskDuration.applyUnsafe(8 * 60),
      monday.minusDays(1).nn,
    )
    val dependentTask = pendingTask(TaskId(UUID.randomUUID().nn), 4)
    val completed = manufacturing(completedId, friday, NonEmptyList.one(completedTask))
    val dependent = manufacturing(manufacturingId, friday, NonEmptyList.one(dependentTask))
    val base = order(orderId, friday, NonEmptyList.of(dependent, completed))
    val dependencies = OrderDependencies.empty.addManufacturingDependencies(manufacturingId, Set(completedId))
    val theOrder = base.copy(data = base.data.withDependencies(dependencies))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices.map(slice => (slice.manufacturingId, slice.day)) shouldEqual List((manufacturingId, monday))

  it should "mark an order with a manufacturing dependency cycle as unplanned" in:
    val firstId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.randomUUID().nn)
    val first = manufacturing(firstId, friday, NonEmptyList.one(pendingTask(TaskId(UUID.randomUUID().nn), 4)))
    val second = manufacturing(manufacturingId, friday, NonEmptyList.one(pendingTask(TaskId(UUID.randomUUID().nn), 4)))
    val dependencies = OrderDependencies.empty
      .addManufacturingDependencies(firstId, Set(manufacturingId))
      .addManufacturingDependencies(manufacturingId, Set(firstId))
    val base = order(orderId, friday, NonEmptyList.of(first, second))
    val theOrder = base.copy(data = base.data.withDependencies(dependencies))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices shouldBe empty
    outcome.unplannedOrders.map(_.orderId) shouldEqual List(orderId)
    outcome.unplannedOrders.head.blockedTasks.head.reason match
      case UnplannedReason.ManufacturingDependencyCycle(cycle) => cycle should contain allOf (firstId, manufacturingId)
      case other => fail(s"Expected a dependency cycle reason, got: $other")

  it should "mark a manufacturing depending on a missing manufacturing as unplanned" in:
    val missingId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.randomUUID().nn)
    val blockedTask = pendingTask(TaskId(UUID.randomUUID().nn), 4)
    val blocked = manufacturing(manufacturingId, friday, NonEmptyList.one(blockedTask))
    val dependencies = OrderDependencies.empty.addManufacturingDependencies(manufacturingId, Set(missingId))
    val base = order(orderId, friday, NonEmptyList.one(blocked))
    val theOrder = base.copy(data = base.data.withDependencies(dependencies))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices shouldBe empty
    outcome.unplannedOrders shouldEqual List(
      UnplannedOrder(
        orderId,
        NonEmptyList.one(UnplannedTask(manufacturingId, blockedTask.id, UnplannedReason.MissingManufacturingDependency(missingId))),
      ),
    )

  it should "mark a task with a missing dependency as unplanned" in:
    val missingTemplate: TaskId = TaskId(UUID.randomUUID().nn)
    val blockedTemplate: TaskId = TaskId(UUID.randomUUID().nn)
    val blockedTask = pendingTask(blockedTemplate, 4)
    val dependencies = ManufacturingDependencies().addTaskDependencies(blockedTemplate, Set(missingTemplate))
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(blockedTask), dependencies)))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA)))

    outcome.slices shouldBe empty
    outcome.unplannedOrders shouldEqual List(
      UnplannedOrder(orderId, NonEmptyList.one(UnplannedTask(manufacturingId, blockedTask.id, UnplannedReason.MissingDependency(missingTemplate)))),
    )

  it should "wait for future contracts and ignore expired contracts" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 8)
    val futureContract = Contract.FullTime(wednesday.toLocalDate)
    val expiredContract = Contract.FixedTerm(monday.toLocalDate.minusDays(10), monday.toLocalDate.minusDays(1))
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(
      request(monday, List(orderId)),
      List(theOrder),
      List(employee(employeeA, contract = expiredContract), employee(employeeB, contract = futureContract)),
    )

    outcome.slices.map(slice => (slice.day, slice.candidateEmployee.employeeId)) shouldEqual List((wednesday, employeeB))

  it should "prefer the task-level employee over the manufacturing-level one" in:
    val taskWithPreference = pendingTask(TaskId(UUID.randomUUID().nn), 4)
    val taskWithFallback = pendingTask(TaskId(UUID.randomUUID().nn), 4)
    val base = manufacturing(manufacturingId, friday, NonEmptyList.of(taskWithPreference, taskWithFallback))
    val withPreferences = ScheduledManufacturing.NotStartedManufacturing(
      base.info.copy(preferredEmployeeId = Some(employeeA), taskPreferredEmployees = Map(taskWithPreference.id -> employeeB)),
    )
    val theOrder = order(orderId, friday, NonEmptyList.one(withPreferences))
    val outcome = scheduleOrFail(request(monday, List(orderId)), List(theOrder), List(employee(employeeA), employee(employeeB)))

    val slicesByTask = outcome.slices.groupBy(_.taskId)
    slicesByTask(taskWithPreference.id).map(_.candidateEmployee.employeeId).toSet shouldEqual Set(employeeB)
    slicesByTask(taskWithFallback.id).map(_.candidateEmployee.employeeId).toSet shouldEqual Set(employeeA)

  it should "complete an empty request without slices or unplanned orders" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 6)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(monday, Nil), List(theOrder), List(employee(employeeA)))

    outcome.slices shouldBe empty
    outcome.unplannedOrders shouldBe empty
    outcome.warnings shouldBe empty

  it should "warn about requested orders that are not in progress" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 6)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val outcome = scheduleOrFail(request(monday, List(orderId, otherOrderId)), List(theOrder), List(employee(employeeA)))

    outcome.warnings.map(_.message) shouldEqual
      List(s"Order $otherOrderId was requested for planning but is not an in-progress order and was skipped")

  "PlanningService" should "complete a feasible planning attempt and publish the completion" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 6)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val planningRequest = request(monday, List(orderId))
    val command = Command.ComputePlan(planningRequest, List(theOrder), List(employee(employeeA)), CompanyCalendar.empty)
    val context = RequestContext(CommandMessage("cmd-1", Instant.now().nn, "production-planning", command), Planning.initial)

    PlanningService[Id].execute(context) match
      case EdomatonResult.Accepted(state, events, notifications) =>
        state shouldBe a[CompletedPlanning]
        // One run is recorded as exactly two events, whatever the number of slices.
        events.toChain.toList should matchPattern { case List(PlanningEvent.PlanningRequested(_), PlanningEvent.ScheduleComputed(_, _)) => }
        notifications.toList shouldEqual List(Notification.PlanningCompleted(planningRequest.id))
      case other => fail(s"Expected an accepted planning attempt, got: $other")

  it should "complete an attempt with unplanned orders and publish an unplanned notification" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 50)
    val theOrder = order(orderId, friday, NonEmptyList.one(manufacturing(manufacturingId, friday, NonEmptyList.one(task))))
    val planningRequest = request(monday, List(orderId))
    val command = Command.ComputePlan(planningRequest, List(theOrder), Nil, CompanyCalendar.empty)
    val context = RequestContext(CommandMessage("cmd-2", Instant.now().nn, "production-planning", command), Planning.initial)
    val expectedUnplanned =
      UnplannedOrder(orderId, NonEmptyList.one(UnplannedTask(manufacturingId, task.id, UnplannedReason.NoFutureCapacity(TaskDuration(50 * 60)))))

    PlanningService[Id].execute(context) match
      case EdomatonResult.Accepted(state, _, notifications) =>
        state shouldBe a[CompletedPlanning]
        notifications.toList shouldEqual List(Notification.OrderUnplanned(expectedUnplanned), Notification.PlanningCompleted(planningRequest.id))
      case other => fail(s"Expected a completed planning attempt, got: $other")

  it should "publish delay notifications when planning delays an order" in:
    val task = pendingTask(TaskId(UUID.randomUUID().nn), 20)
    val theOrder = order(orderId, monday, NonEmptyList.one(manufacturing(manufacturingId, monday, NonEmptyList.one(task))))
    val planningRequest = request(monday, List(orderId))
    val command = Command.ComputePlan(planningRequest, List(theOrder), List(employee(employeeA)), CompanyCalendar.empty)
    val context = RequestContext(CommandMessage("cmd-3", Instant.now().nn, "production-planning", command), Planning.initial)

    PlanningService[Id].execute(context) match
      case EdomatonResult.Accepted(_, _, notifications) =>
        notifications.toList shouldEqual List(
          Notification.OrderDelayed(orderId, monday, wednesday),
          Notification.ManufacturingDelayed(orderId, manufacturingId, monday, wednesday),
          Notification.PlanningCompleted(planningRequest.id),
        )
      case other => fail(s"Expected an accepted planning attempt, got: $other")
end SchedulingServiceTest
