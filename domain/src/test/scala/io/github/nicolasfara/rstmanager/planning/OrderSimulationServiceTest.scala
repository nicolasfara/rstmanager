package io.github.nicolasfara.rstmanager.planning

import java.util.UUID

import io.github.nicolasfara.rstmanager.customer.domain.CustomerId
import io.github.nicolasfara.rstmanager.hr.domain.*
import io.github.nicolasfara.rstmanager.hr.domain.calendar.CompanyCalendar
import io.github.nicolasfara.rstmanager.planning.OrderSimulationService.{ SimulationDemand, SimulationResult }
import io.github.nicolasfara.rstmanager.time.JodaInterop.*
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.{
  Manufacturing,
  ManufacturingCode,
  ManufacturingDependencies,
  ManufacturingId,
  ManufacturingName,
}
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.{
  ScheduledManufacturing,
  ScheduledManufacturingId,
  ScheduledManufacturingInfo,
}
import io.github.nicolasfara.rstmanager.work.domain.order.{ OrderData, OrderId, OrderNumber, OrderPriority }
import io.github.nicolasfara.rstmanager.work.domain.order.Order.InProgressOrder
import io.github.nicolasfara.rstmanager.work.domain.task.{ Task, TaskDuration, TaskId, TaskName }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTask.PendingTask
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTaskId

import cats.data.NonEmptyList
import com.github.nscala_time.time.Imports.DateTime
import io.github.iltotore.iron.*
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class OrderSimulationServiceTest extends AnyFlatSpecLike:
  private val monday: DateTime = DateTime.parse("2026-06-15")
  private val tuesday: DateTime = monday.plusDays(1).nn
  private val wednesday: DateTime = monday.plusDays(2).nn

  private val employeeA: EmployeeId = EmployeeId(UUID.fromString("00000000-0000-0000-0000-0000000000a1").nn)

  private def employee(id: EmployeeId): Employee =
    Employee(
      id,
      EmployeeInfo("Mario".refineUnsafe[Name], "Rossi".refineUnsafe[Surname]),
      Contract.FullTime(monday.calendarDay.minusYears(1)),
      BudgetHours(WeeklyHours.applyUnsafe(40), Nil),
    )

  // Scenarios are expressed in whole hours; the domain stores minutes, so hour figures are scaled by 60.
  private def existingOrder(id: OrderId, hours: Int): InProgressOrder =
    val manufacturing = ScheduledManufacturing.NotStartedManufacturing(
      ScheduledManufacturingInfo(
        ScheduledManufacturingId(UUID.randomUUID().nn),
        "MFG-EXISTING".refineUnsafe[ManufacturingCode],
        monday.plusDays(5).nn,
        NonEmptyList.one(PendingTask(ScheduledTaskId(UUID.randomUUID().nn), TaskId(UUID.randomUUID().nn), TaskDuration.applyUnsafe(hours * 60))),
        ManufacturingDependencies(),
      ),
    )
    InProgressOrder(
      OrderData(
        id,
        s"ORD-$id".refineUnsafe[OrderNumber],
        CustomerId(UUID.randomUUID().nn),
        monday.minusDays(7).nn,
        monday.plusDays(5).nn,
        OrderPriority.Normal,
        NonEmptyList.one(manufacturing),
      ),
      monday.plusDays(5).nn,
    )
  end existingOrder

  private def catalogTask(id: TaskId, name: String, hours: Int): Task =
    Task(id, name.refineUnsafe[TaskName], None, TaskDuration.applyUnsafe(hours * 60))

  private def template(taskIds: NonEmptyList[TaskId], dependencies: ManufacturingDependencies): Manufacturing =
    Manufacturing(
      ManufacturingId(UUID.randomUUID().nn),
      "MFG-TPL".refineUnsafe[ManufacturingCode],
      "Serramenti".refineUnsafe[ManufacturingName],
      None,
      taskIds,
      dependencies,
    )

  private def simulateOrFail(
      openOrders: List[InProgressOrder],
      employees: List[Employee],
      demand: SimulationDemand,
  ): SimulationResult =
    OrderSimulationService.simulate(monday, openOrders, employees, CompanyCalendar.empty, demand)

  "OrderSimulationService" should "estimate the completion date of a total-hours demand on an empty plan" in:
    val result = simulateOrFail(Nil, List(employee(employeeA)), SimulationDemand.TotalDuration(TaskDuration(20 * 60)))

    result.totalMinutes shouldEqual 20 * 60
    result.startDate shouldEqual Some(monday)
    result.estimatedCompletionDate shouldEqual Some(wednesday)
    result.unplannedReasons shouldBe empty

  it should "plan the simulated order after the existing commitments" in:
    // The existing order fills Monday entirely (8h), so the simulated 8 hours only start on Tuesday.
    val result =
      simulateOrFail(
        List(existingOrder(OrderId(UUID.randomUUID().nn), 8)),
        List(employee(employeeA)),
        SimulationDemand.TotalDuration(TaskDuration(8 * 60)),
      )

    result.startDate shouldEqual Some(tuesday)
    result.estimatedCompletionDate shouldEqual Some(tuesday)

  it should "respect catalog task dependencies in the manufacturing-based mode" in:
    val cutting: TaskId = TaskId(UUID.randomUUID().nn)
    val assembly: TaskId = TaskId(UUID.randomUUID().nn)
    val dependencies = ManufacturingDependencies().addTaskDependencies(assembly, Set(cutting))
    val selection = NonEmptyList.one(
      template(NonEmptyList.of(cutting, assembly), dependencies) ->
        NonEmptyList.of(catalogTask(cutting, "Taglio", 8), catalogTask(assembly, "Assemblaggio", 4)),
    )
    val result = simulateOrFail(Nil, List(employee(employeeA)), SimulationDemand.FromManufacturings(selection))

    result.totalMinutes shouldEqual 12 * 60
    result.startDate shouldEqual Some(monday)
    // The dependent 4h task can only run the day after the 8h prerequisite completes.
    result.estimatedCompletionDate shouldEqual Some(tuesday)

  it should "honour the template per-task duration overrides like a real order created from the catalog" in:
    val cutting: TaskId = TaskId(UUID.randomUUID().nn)
    val selection = NonEmptyList.one(
      template(NonEmptyList.one(cutting), ManufacturingDependencies())
        .copy(taskDurations = Map(cutting -> TaskDuration(2 * 60))) -> NonEmptyList.one(catalogTask(cutting, "Taglio", 8)),
    )
    val result = simulateOrFail(Nil, List(employee(employeeA)), SimulationDemand.FromManufacturings(selection))

    result.totalMinutes shouldEqual 2 * 60
    result.estimatedCompletionDate shouldEqual Some(monday)

  it should "report the simulated order as unfeasible when there is no workforce" in:
    val result = simulateOrFail(Nil, Nil, SimulationDemand.TotalDuration(TaskDuration(8 * 60)))

    result.estimatedCompletionDate shouldEqual None
    result.startDate shouldEqual None
    result.unplannedReasons should not be empty
end OrderSimulationServiceTest
