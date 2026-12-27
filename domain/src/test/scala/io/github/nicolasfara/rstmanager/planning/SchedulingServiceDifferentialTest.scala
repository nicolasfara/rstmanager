package io.github.nicolasfara.rstmanager.planning

import java.time.LocalDate

import io.github.nicolasfara.rstmanager.customer.domain.CustomerId
import io.github.nicolasfara.rstmanager.hr.domain.*
import io.github.nicolasfara.rstmanager.hr.domain.calendar.{ ClosureId, CompanyCalendar, CompanyClosure }
import io.github.nicolasfara.rstmanager.time.JodaInterop.*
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

import cats.data.NonEmptyList
import com.github.nscala_time.time.Imports.DateTime
import io.github.iltotore.iron.*
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/**
 * Differential test of the scheduler: the optimized [[SchedulingService]] must compute exactly the outcome of [[SchedulingServiceOracle]], the frozen
 * implementation that re-checked the future capacity of an employee on every saturated day.
 *
 * The generated workforce mixes open-ended, fixed-term (also already ended) and override-only employees, vacations and working-day overrides (valid
 * ones: never inside a vacation, as [[Employee.checkInvariants]] requires), and company closures; the orders mix priorities, deadlines, task and
 * manufacturing dependencies, preferred employees, and work already in progress or done.
 */
class SchedulingServiceDifferentialTest extends AnyFlatSpecLike, ScalaCheckPropertyChecks:
  given PropertyCheckConfiguration = PropertyCheckConfiguration(minSuccessful = 300)

  private val monday: DateTime = DateTime.parse("2026-06-15")

  private def day(offset: Int): DateTime = monday.plusDays(offset).nn

  private def date(offset: Int): LocalDate = day(offset).calendarDay

  private val genEmployee: Gen[Employee] =
    for
      id <- Gen.uuid.map(EmployeeId(_))
      weeklyHours <- Gen.oneOf(0, 4, 8, 20, 38, 40, 60)
      start <- Gen.choose(-30, 10)
      lastDay <- Gen.option(Gen.choose(-10, 40))
      vacation <- Gen.option(Gen.zip(Gen.choose(-5, 30), Gen.choose(0, 6)))
      workingDays <- Gen.listOf(Gen.zip(Gen.choose(-5, 40), Gen.choose(0, 10)))
    yield
      val contract = lastDay.fold(Contract.FullTime(date(start)))(end => Contract.FixedTerm(date(start), date(math.max(start, end))))
      val vacationOverride = vacation.map((from, length) => VacationOverride(date(from), date(from + length)))
      val dayOverrides = workingDays
        .distinctBy(_._1)
        .filterNot((offset, _) => vacationOverride.exists(_.covers(date(offset))))
        .map((offset, hours) => WorkingDayOverride(DailyHours.applyUnsafe(hours), None, date(offset)))
      Employee(
        id,
        EmployeeInfo("Mario".refineUnsafe[Name], "Rossi".refineUnsafe[Surname]),
        contract,
        BudgetHours(WeeklyHours.applyUnsafe(weeklyHours), vacationOverride.toList ++ dayOverrides),
      )

  private val genCalendar: Gen[CompanyCalendar] =
    for
      period <- Gen.option(Gen.zip(Gen.uuid, Gen.choose(0, 30), Gen.choose(0, 4)))
      annual <- Gen.option(Gen.zip(Gen.uuid, Gen.choose(16, 30)))
    yield
      val periods = period.toList.flatMap { (id, from, length) =>
        CompanyClosure.createPeriod(ClosureId(id), date(from), date(from + length), "Chiusura").toOption.toList
      }
      val annuals = annual.toList.flatMap((id, dayOfMonth) => CompanyClosure.createAnnual(ClosureId(id), 6, dayOfMonth, "Festa").toOption.toList)
      CompanyCalendar(periods ++ annuals)

  private val genTask: Gen[ScheduledTask] =
    for
      id <- Gen.uuid.map(ScheduledTaskId(_))
      template <- Gen.uuid.map(TaskId(_))
      minutes <- Gen.choose(1, 30 * 60)
      progress <- Gen.frequency(6 -> 0, 3 -> 1, 1 -> 2)
    yield progress match
      case 0 => ScheduledTask.PendingTask(id, template, TaskDuration.applyUnsafe(minutes))
      case 1 => ScheduledTask.InProgressTask(id, template, TaskDuration.applyUnsafe(minutes), TaskDuration.applyUnsafe(minutes / 2))
      case _ => ScheduledTask.CompletedTask(id, template, TaskDuration.applyUnsafe(minutes), TaskDuration.applyUnsafe(minutes), monday)

  private def genManufacturing(employees: List[Employee]): Gen[ScheduledManufacturing] =
    for
      id <- Gen.uuid.map(ScheduledManufacturingId(_))
      tasks <- Gen.choose(1, 3).flatMap(Gen.listOfN(_, genTask))
      chained <- Gen.prob(0.5)
      deadline <- Gen.choose(0, 40)
      preferred <- if employees.isEmpty then Gen.const(None) else Gen.option(Gen.oneOf(employees.map(_.id)))
      taskPreferred <- if employees.isEmpty then Gen.const(Nil) else Gen.listOf(Gen.zip(Gen.oneOf(tasks.map(_.id)), Gen.oneOf(employees.map(_.id))))
    yield
      val templates = tasks.map(_.taskId)
      val dependencies =
        if chained then ManufacturingDependencies.fromEdgePairs(templates.drop(1).zip(templates)) else ManufacturingDependencies()
      ScheduledManufacturing.NotStartedManufacturing(
        ScheduledManufacturingInfo(
          id,
          "MFG".refineUnsafe[ManufacturingCode],
          day(deadline),
          NonEmptyList.fromListUnsafe(tasks),
          dependencies,
          preferredEmployeeId = preferred,
          taskPreferredEmployees = taskPreferred.toMap,
        ),
      )

  private def genOrder(employees: List[Employee]): Gen[InProgressOrder] =
    for
      id <- Gen.uuid.map(OrderId(_))
      customer <- Gen.uuid.map(CustomerId(_))
      manufacturings <- Gen.choose(1, 3).flatMap(Gen.listOfN(_, genManufacturing(employees)))
      linked <- Gen.prob(0.4)
      urgent <- Gen.prob(0.3)
      created <- Gen.choose(1, 20)
      deadline <- Gen.choose(0, 40)
    yield
      val ids = manufacturings.map(_.info.id)
      val dependencies = if linked then OrderDependencies.fromEdgePairs(ids.drop(1).zip(ids)) else OrderDependencies.empty
      InProgressOrder(
        OrderData(
          id,
          "ORD-1".refineUnsafe[OrderNumber],
          customer,
          monday.minusDays(created).nn,
          day(deadline),
          if urgent then OrderPriority.Urgent else OrderPriority.Normal,
          NonEmptyList.fromListUnsafe(manufacturings),
          dependencies = dependencies,
        ),
        day(deadline),
      )

  private val genScenario: Gen[(PlanningRequest, List[Order], List[Employee], CompanyCalendar)] =
    for
      employees <- Gen.choose(0, 4).flatMap(Gen.listOfN(_, genEmployee))
      orders <- Gen.choose(1, 4).flatMap(Gen.listOfN(_, genOrder(employees)))
      calendar <- genCalendar
      startOffset <- Gen.choose(0, 2)
      requestedHour <- Gen.choose(0, 20)
      requestId <- Gen.uuid.map(PlanningRequestId(_))
      skipped <- Gen.option(Gen.uuid.map(OrderId(_)))
    yield
      val request = PlanningRequest(
        requestId,
        day(startOffset),
        PlanningTrigger.DailyPlanning,
        monday.plusHours(requestedHour).nn,
        orders.map(_.data.id) ++ skipped.toList,
      )
      (request, orders, employees, calendar)

  "The optimized SchedulingService" should "compute exactly the outcome of the frozen reference implementation" in:
    forAll(genScenario) { case (request, orders, employees, calendar) =>
      SchedulingService.computeSchedule(request, orders, employees, calendar) shouldEqual
        SchedulingServiceOracle.computeSchedule(request, orders, employees, calendar)
    }
end SchedulingServiceDifferentialTest
