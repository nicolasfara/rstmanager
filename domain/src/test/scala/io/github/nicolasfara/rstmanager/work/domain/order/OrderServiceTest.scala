package io.github.nicolasfara.rstmanager.work.domain.order

import java.time.{ Instant, ZoneOffset, ZonedDateTime }
import java.util.UUID

import io.github.nicolasfara.rstmanager.customer.domain.CustomerId
import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.time.DateTimes
import io.github.nicolasfara.rstmanager.time.DateTimes.*
import io.github.nicolasfara.rstmanager.warehouse.domain.{ Amount, Quantity, UnitPrice }
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.{ ManufacturingCode, ManufacturingDependencies }
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.*
import io.github.nicolasfara.rstmanager.work.domain.order.Order.*
import io.github.nicolasfara.rstmanager.work.domain.order.OrderError.*
import io.github.nicolasfara.rstmanager.work.domain.order.OrderService.{ Command, Notification }
import io.github.nicolasfara.rstmanager.work.domain.order.events.OrderEvent.*
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTask, ScheduledTaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTask.InProgressTask

import cats.Id
import cats.data.NonEmptyList
import cats.syntax.all.*
import edomata.core.{ CommandMessage, EdomatonResult, RequestContext }
import edomata.syntax.all.*
import io.github.iltotore.iron.*
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class OrderServiceTest extends AnyFlatSpecLike:
  private val day: ZonedDateTime = ZonedDateTime.parse("2026-06-15T00:00:00Z")
  private val nextDay: ZonedDateTime = day.plusDays(1).nn
  private val orderId: OrderId = OrderId(UUID.fromString("00000000-0000-0000-0000-000000000101").nn)
  private val customerId: CustomerId = CustomerId(UUID.fromString("00000000-0000-0000-0000-000000000102").nn)
  private val manufacturingId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000103").nn)
  private val taskId: ScheduledTaskId = ScheduledTaskId(UUID.fromString("00000000-0000-0000-0000-000000000104").nn)
  private val templateTaskId: TaskId = TaskId(UUID.fromString("00000000-0000-0000-0000-000000000105").nn)
  private val otherTaskId: ScheduledTaskId = ScheduledTaskId(UUID.fromString("00000000-0000-0000-0000-000000000107").nn)
  private val secondManufacturingId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000108").nn)
  private val pendingTaskId: ScheduledTaskId = ScheduledTaskId(UUID.fromString("00000000-0000-0000-0000-000000000112").nn)

  private val profile: MaterialId = MaterialId(UUID.fromString("00000000-0000-0000-0000-000000000901").nn)
  private val glass: MaterialId = MaterialId(UUID.fromString("00000000-0000-0000-0000-000000000902").nn)

  /** 2.5 m of profile at 18.50 €/m (46.25 €) and 2 panes of glass at 12.50 € (25.00 €). */
  private val materials: List[ScheduledMaterial] =
    List(ScheduledMaterial(profile, Quantity(2500L), UnitPrice(185000L)), ScheduledMaterial(glass, Quantity(2000L), UnitPrice(125000L)))

  private def orderData(): OrderData =
    orderData(NonEmptyList.one(manufacturing()))

  private def orderData(manufacturings: NonEmptyList[ScheduledManufacturing]): OrderData =
    OrderData(
      orderId,
      "ORD-101".refineUnsafe[OrderNumber],
      customerId,
      day,
      nextDay,
      OrderPriority.Normal,
      manufacturings,
    )

  private def manufacturing(): ScheduledManufacturing =
    manufacturing(manufacturingId, NonEmptyList.one(task()))

  private def manufacturing(tasks: NonEmptyList[ScheduledTask]): ScheduledManufacturing =
    manufacturing(manufacturingId, tasks)

  private def manufacturing(
      id: ScheduledManufacturingId,
      tasks: NonEmptyList[ScheduledTask],
  ): ScheduledManufacturing =
    ScheduledManufacturing.NotStartedManufacturing(
      ScheduledManufacturingInfo(
        id,
        "MFG-TEST".refineUnsafe[ManufacturingCode],
        nextDay,
        tasks,
        ManufacturingDependencies(),
      ),
    )

  private def task(): InProgressTask =
    task(taskId)

  private def task(id: ScheduledTaskId): InProgressTask =
    InProgressTask(id, templateTaskId, TaskDuration(8), TaskDuration(0))

  private def twoManufacturingsData(): OrderData =
    orderData(NonEmptyList.of(manufacturing(), manufacturing(secondManufacturingId, NonEmptyList.one(task(otherTaskId)))))

  private def run(
      command: Command,
      state: Order,
  ): EdomatonResult[Order, io.github.nicolasfara.rstmanager.work.domain.order.events.OrderEvent, OrderError, Notification] =
    val message = CommandMessage("message-1", Instant.parse("2026-06-14T12:00:00Z").nn, orderId.toString, command)
    OrderService[Id].execute(RequestContext(message, state))

  private def rejectionOf(
      result: EdomatonResult[Order, io.github.nicolasfara.rstmanager.work.domain.order.events.OrderEvent, OrderError, Notification],
  ): List[OrderError] =
    result match
      case EdomatonResult.Rejected(_, reasons) => reasons.toChain.toList
      case other => fail(s"Expected a rejection, got: $other")

  "OrderService" should "create an order through the event-sourced service" in:
    val data = orderData()
    val result = run(Command.Create(data, nextDay), NewOrder)

    result match
      case EdomatonResult.Accepted(newState, events, notifications) =>
        newState shouldEqual InProgressOrder(data, nextDay)
        events.toChain.toList shouldEqual List(OrderCreated(data, nextDay))
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
      case other => fail(s"Unexpected result: $other")

  it should "preserve aggregate rejections for invalid commands" in:
    val result = run(Command.Deliver, NewOrder)

    result match
      case EdomatonResult.Rejected(notifications, reasons) =>
        reasons.toChain.toList shouldEqual List(OrderMustBeCompleted)
        notifications shouldBe empty
      case other => fail(s"Unexpected result: $other")

  it should "route lifecycle commands to aggregate decisions" in:
    val data = orderData()
    val result = run(Command.Suspend(None), InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Accepted(newState: SuspendedOrder, events, notifications) =>
        newState.data shouldEqual data
        newState.promisedDeliveryDate shouldEqual nextDay
        events.toChain.toList should matchPattern { case List(OrderSuspended(_, None)) => }
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
      case other => fail(s"Unexpected result: $other")

  it should "delegate nested task commands through the order aggregate" in:
    val data = orderData(NonEmptyList.one(manufacturing(tasks = NonEmptyList.of(task(), task(otherTaskId)))))
    val result = run(Command.CompleteTask(manufacturingId, taskId, TaskDuration(8)), InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        newState.data.id shouldEqual data.id
        events.toChain.toList match
          case List(ManufacturingTaskCompleted(eventManufacturingId, eventTaskId, _, Some(_))) =>
            (eventManufacturingId, eventTaskId) shouldEqual (manufacturingId, taskId)
          case other => fail(s"Unexpected events: $other")
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
      case other => fail(s"Unexpected result: $other")

  it should "set a task's absolute progress, completing the manufacturing and, with it, the order" in:
    val data = orderData()
    val result = run(Command.SetTaskProgress(manufacturingId, taskId, TaskDuration(8)), InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Accepted(newState: CompletedOrder, events, notifications) =>
        events.toChain.toList match
          case List(ManufacturingTaskProgressSet(eventManufacturingId, eventTaskId, _, Some(_)), OrderCompleted(_)) =>
            (eventManufacturingId, eventTaskId) shouldEqual (manufacturingId, taskId)
          case other => fail(s"Unexpected events: $other")
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
        newState.data.setOfManufacturing.head shouldBe a[ScheduledManufacturing.CompletedManufacturing]
      case other => fail(s"Unexpected result: $other")

  it should "change a task's total expected hours" in:
    val data = orderData()
    val result = run(Command.ChangeTaskExpectedHours(manufacturingId, taskId, TaskDuration(16)), InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        events.toChain.toList match
          case List(ManufacturingTaskExpectedHoursChanged(eventManufacturingId, eventTaskId, _, Some(_))) =>
            (eventManufacturingId, eventTaskId) shouldEqual (manufacturingId, taskId)
          case other => fail(s"Unexpected events: $other")
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
        newState.data.setOfManufacturing.head.info.tasks.head.expectedDuration shouldEqual TaskDuration(16)
      case other => fail(s"Unexpected result: $other")

  it should "set and clear a task's preferred employee" in:
    val employeeId = EmployeeId(UUID.fromString("00000000-0000-0000-0000-000000000109").nn)
    val data = orderData()
    val afterSet = run(Command.SetTaskPreferredEmployee(manufacturingId, taskId, Some(employeeId)), InProgressOrder(data, nextDay))

    val stateWithEmployee = afterSet match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        events.toChain.toList match
          case List(ManufacturingTaskPreferredEmployeeChanged(eventManufacturingId, eventTaskId, eventEmployeeId, _)) =>
            eventManufacturingId shouldEqual manufacturingId
            eventTaskId shouldEqual taskId
            eventEmployeeId shouldEqual Some(employeeId)
          case other => fail(s"Unexpected events: $other")
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
        newState.data.setOfManufacturing.head.info.taskPreferredEmployees shouldEqual Map(taskId -> employeeId)
        newState
      case other => fail(s"Unexpected result: $other")

    run(Command.SetTaskPreferredEmployee(manufacturingId, taskId, None), stateWithEmployee) match
      case EdomatonResult.Accepted(newState: InProgressOrder, _, _) =>
        newState.data.setOfManufacturing.head.info.taskPreferredEmployees shouldBe empty
      case other => fail(s"Unexpected result: $other")

  it should "reject setting the preferred employee of an unknown task" in:
    val employeeId = EmployeeId(UUID.fromString("00000000-0000-0000-0000-000000000109").nn)
    val unknownTaskId: ScheduledTaskId = ScheduledTaskId(UUID.fromString("00000000-0000-0000-0000-00000000010a").nn)
    val result = run(Command.SetTaskPreferredEmployee(manufacturingId, unknownTaskId, Some(employeeId)), InProgressOrder(orderData(), nextDay))

    result match
      case EdomatonResult.Rejected(notifications, reasons) =>
        reasons.toChain.toList should matchPattern { case List(ManufacturingError(_)) => }
        notifications shouldBe empty
      case other => fail(s"Unexpected result: $other")

  it should "change a manufacturing work deadline" in:
    val data = orderData()
    val newCompletionDate = nextDay.plusDays(2).nn
    val result = run(Command.ChangeManufacturingCompletionDate(manufacturingId, newCompletionDate), InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        events.toChain.toList match
          case List(ManufacturingCompletionDateChanged(eventManufacturingId, eventCompletionDate, _)) =>
            eventManufacturingId shouldEqual manufacturingId
            eventCompletionDate shouldEqual newCompletionDate
          case other => fail(s"Unexpected events: $other")
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
        newState.data.setOfManufacturing.head.info.completionDate shouldEqual newCompletionDate
      case other => fail(s"Unexpected result: $other")

  it should "surface nested aggregate errors" in:
    val unknownManufacturingId = ScheduledManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000106").nn)
    val data = orderData()
    val result = run(Command.CompleteTask(unknownManufacturingId, taskId, TaskDuration(8)), InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Rejected(notifications, reasons) =>
        reasons.toChain.toList shouldEqual List(ManufacturingNotFound(unknownManufacturingId))
        notifications shouldBe empty
      case other => fail(s"Unexpected result: $other")

  it should "replace the dependency graph between the order manufacturings" in:
    val data = twoManufacturingsData()
    val dependencies = OrderDependencies.empty.addManufacturingDependencies(secondManufacturingId, Set(manufacturingId))
    val result = run(Command.ChangeManufacturingDependencies(dependencies), InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        newState.data.dependencies.dependenciesOf(secondManufacturingId) shouldEqual Set(manufacturingId)
        events.toChain.toList should matchPattern { case List(ManufacturingDependenciesChanged(_, _)) => }
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
      case other => fail(s"Unexpected result: $other")

  it should "reject a manufacturing dependency graph referencing unknown manufacturings" in:
    val unknownId = ScheduledManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000109").nn)
    val data = twoManufacturingsData()
    val dependencies = OrderDependencies.empty.addManufacturingDependencies(secondManufacturingId, Set(unknownId))
    val result = run(Command.ChangeManufacturingDependencies(dependencies), InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Rejected(_, reasons) =>
        reasons.toChain.toList shouldEqual List(UnknownManufacturingInDependencies(Set(unknownId)))
      case other => fail(s"Unexpected result: $other")

  it should "reject a cyclic manufacturing dependency graph" in:
    val data = twoManufacturingsData()
    val dependencies = OrderDependencies.empty
      .addManufacturingDependencies(secondManufacturingId, Set(manufacturingId))
      .addManufacturingDependencies(manufacturingId, Set(secondManufacturingId))
    val result = run(Command.ChangeManufacturingDependencies(dependencies), InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Rejected(_, reasons) =>
        reasons.toChain.toList should matchPattern { case List(ManufacturingDependencyCycle(_)) => }
      case other => fail(s"Unexpected result: $other")

  it should "replace the task dependency graph of a manufacturing" in:
    val secondTemplateId: TaskId = TaskId(UUID.fromString("00000000-0000-0000-0000-00000000010a").nn)
    val secondTask = InProgressTask(otherTaskId, secondTemplateId, TaskDuration(8), TaskDuration(0))
    val data = orderData(NonEmptyList.one(manufacturing(NonEmptyList.of(task(), secondTask))))
    val dependencies = ManufacturingDependencies().addTaskDependencies(secondTemplateId, Set(templateTaskId))
    val result = run(Command.ChangeTaskDependencies(manufacturingId, dependencies), InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        newState.data.setOfManufacturing.head.info.dependencies.dependenciesOf(secondTemplateId) shouldEqual Set(templateTaskId)
        events.toChain.toList match
          case List(TaskDependenciesChanged(eventManufacturingId, _, _)) => eventManufacturingId shouldEqual manufacturingId
          case other => fail(s"Unexpected events: $other")
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
      case other => fail(s"Unexpected result: $other")

  it should "reject task dependencies referencing tasks outside the manufacturing" in:
    val unknownTemplateId: TaskId = TaskId(UUID.fromString("00000000-0000-0000-0000-00000000010b").nn)
    val data = orderData()
    val dependencies = ManufacturingDependencies().addTaskDependencies(templateTaskId, Set(unknownTemplateId))
    val result = run(Command.ChangeTaskDependencies(manufacturingId, dependencies), InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Rejected(_, reasons) =>
        reasons.toChain.toList shouldEqual List(UnknownTaskInDependencies(manufacturingId, Set(unknownTemplateId)))
      case other => fail(s"Unexpected result: $other")

  it should "reject creating an order whose manufacturing dependency graph is invalid" in:
    val unknownId = ScheduledManufacturingId(UUID.fromString("00000000-0000-0000-0000-00000000010c").nn)
    val data = twoManufacturingsData()
      .withDependencies(OrderDependencies.empty.addManufacturingDependencies(manufacturingId, Set(unknownId)))
    val result = run(Command.Create(data, nextDay), NewOrder)

    result match
      case EdomatonResult.Rejected(_, reasons) =>
        reasons.toChain.toList shouldEqual List(UnknownManufacturingInDependencies(Set(unknownId)))
      case other => fail(s"Unexpected result: $other")

  it should "reopen a completed order back to in progress" in:
    val data = orderData()
    val result = run(Command.Reopen, CompletedOrder(data, nextDay))

    result match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        newState.data shouldEqual data
        newState.promisedDeliveryDate shouldEqual data.deliveryDate
        events.toChain.toList should matchPattern { case List(OrderReactivated(_)) => }
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
      case other => fail(s"Unexpected result: $other")

  it should "reopen a cancelled order back to in progress" in:
    val data = orderData()
    val result = run(Command.Reopen, CancelledOrder(data, nextDay, None))

    result match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        newState.data shouldEqual data
        events.toChain.toList should matchPattern { case List(OrderReactivated(_)) => }
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
      case other => fail(s"Unexpected result: $other")

  it should "reject reopening an order that is neither cancelled nor completed" in:
    val data = orderData()
    val result = run(Command.Reopen, InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Rejected(_, reasons) =>
        reasons.toChain.toList shouldEqual List(OnlyCancelledOrCompletedOrdersCanBeReopened)
      case other => fail(s"Unexpected result: $other")

  it should "allow adding a manufacturing after reopening a completed order" in:
    val data = orderData()
    val reopened = run(Command.Reopen, CompletedOrder(data, nextDay)) match
      case EdomatonResult.Accepted(newState: InProgressOrder, _, _) => newState
      case other => fail(s"Unexpected result: $other")
    val added = manufacturing(secondManufacturingId, NonEmptyList.one(task(otherTaskId)))
    val result = run(Command.AddManufacturing(added), reopened)

    result match
      case EdomatonResult.Accepted(newState: InProgressOrder, _, _) =>
        newState.data.setOfManufacturing.toList.map(_.info.id) should contain(secondManufacturingId)
      case other => fail(s"Unexpected result: $other")

  it should "stamp events with the command time instead of reading the clock" in:
    val commandTime = DateTimes.at(Instant.parse("2026-06-14T12:00:00Z").nn, ZoneOffset.UTC)
    val data = orderData(NonEmptyList.one(manufacturing(tasks = NonEmptyList.of(task(), task(otherTaskId)))))

    run(Command.Suspend(None), InProgressOrder(data, nextDay)) match
      case EdomatonResult.Accepted(newState: SuspendedOrder, _, _) => newState.pausedOn.epochMilli shouldEqual commandTime.epochMilli
      case other => fail(s"Unexpected result: $other")
    run(Command.CompleteTask(manufacturingId, taskId, TaskDuration(8)), InProgressOrder(data, nextDay)) match
      case EdomatonResult.Accepted(_, events, _) =>
        events.toChain.toList match
          case List(ManufacturingTaskCompleted(_, _, _, Some(occurredOn))) => occurredOn.epochMilli shouldEqual commandTime.epochMilli
          case other => fail(s"Unexpected events: $other")
      case other => fail(s"Unexpected result: $other")

  it should "keep a suspended order suspended when nested manufacturings and tasks are edited" in:
    val employeeId = EmployeeId(UUID.fromString("00000000-0000-0000-0000-000000000109").nn)
    val pausedOn = day.plusHours(3).nn
    val reason = Some("Waiting for materials".refineUnsafe[SuspensionReason])
    val suspended =
      SuspendedOrder(orderData(NonEmptyList.one(manufacturing(tasks = NonEmptyList.of(task(), task(otherTaskId))))), nextDay, pausedOn, reason)
    val commands = List(
      Command.ChangeManufacturingDescription(manufacturingId, Some("Updated")),
      Command.ChangeManufacturingCompletionDate(manufacturingId, nextDay.plusDays(3).nn),
      Command.ChangeManufacturingStatus(manufacturingId, ManufacturingStatus.Paused, None),
      Command.SetPreferredEmployee(manufacturingId, Some(employeeId)),
      Command.SetTaskPreferredEmployee(manufacturingId, taskId, Some(employeeId)),
      Command.SetTaskProgress(manufacturingId, taskId, TaskDuration(4)),
      Command.ChangeTaskExpectedHours(manufacturingId, taskId, TaskDuration(12)),
      Command.CompleteTask(manufacturingId, taskId, TaskDuration(8)),
      Command.RemoveManufacturingTask(manufacturingId, otherTaskId),
      Command.ChangeTaskDependencies(manufacturingId, ManufacturingDependencies()),
      Command.ChangeManufacturingDependencies(OrderDependencies.empty),
    )

    commands.foreach { command =>
      withClue(s"$command: ") {
        run(command, suspended) match
          case EdomatonResult.Accepted(newState: SuspendedOrder, _, _) =>
            newState.pausedOn shouldEqual pausedOn
            newState.reason shouldEqual reason
            newState.promisedDeliveryDate shouldEqual nextDay
          case other => fail(s"Unexpected result: $other")
      }
    }

  it should "complete the order once its last task completes its last open manufacturing" in:
    val data = orderData()
    val result = run(Command.CompleteTask(manufacturingId, taskId, TaskDuration(8)), InProgressOrder(data, nextDay))

    result match
      case EdomatonResult.Accepted(newState: CompletedOrder, events, notifications) =>
        newState.data.setOfManufacturing.head shouldBe a[ScheduledManufacturing.CompletedManufacturing]
        newState.reopenTo shouldBe None
        events.toChain.toList should matchPattern { case List(ManufacturingTaskCompleted(_, _, _, _), OrderCompleted(_)) => }
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
      case other => fail(s"Unexpected result: $other")

  it should "keep the order in progress while another manufacturing is still open" in:
    run(Command.CompleteTask(manufacturingId, taskId, TaskDuration(8)), InProgressOrder(twoManufacturingsData(), nextDay)) match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, _) =>
        newState.data.setOfManufacturing.head shouldBe a[ScheduledManufacturing.CompletedManufacturing]
        events.toChain.toList should matchPattern { case List(ManufacturingTaskCompleted(_, _, _, _)) => }
      case other => fail(s"Unexpected result: $other")

  it should "complete a suspended order once all its work is done" in:
    run(Command.CompleteTask(manufacturingId, taskId, TaskDuration(8)), SuspendedOrder(orderData(), nextDay, day, None)) match
      case EdomatonResult.Accepted(_: CompletedOrder, _, _) => succeed
      case other => fail(s"Unexpected result: $other")

  it should "complete the order when its last open manufacturing is completed by hand" in:
    val doneFirst = ScheduledManufacturing.CompletedManufacturing(
      manufacturing().info.copy(tasks = NonEmptyList.one(ScheduledTask.CompletedTask(taskId, templateTaskId, TaskDuration(8), TaskDuration(8), day))),
      day,
      day,
    )
    val second = manufacturing(
      secondManufacturingId,
      NonEmptyList.one(ScheduledTask.CompletedTask(otherTaskId, templateTaskId, TaskDuration(8), TaskDuration(8), day)),
    )
    val state = InProgressOrder(orderData(NonEmptyList.of(doneFirst, second)), nextDay)
    run(Command.ChangeManufacturingStatus(secondManufacturingId, ManufacturingStatus.Completed, None), state) match
      case EdomatonResult.Accepted(newState: CompletedOrder, events, _) =>
        newState.data.allManufacturingsCompleted shouldBe true
        events.toChain.toList should matchPattern { case List(ManufacturingStatusChanged(_, _, _, _), OrderCompleted(_)) => }
      case other => fail(s"Unexpected result: $other")

  it should "complete the manufacturing, and the order, when its last open task is removed" in:
    val done = ScheduledTask.CompletedTask(taskId, templateTaskId, TaskDuration(8), TaskDuration(8), day)
    val state = InProgressOrder(orderData(NonEmptyList.one(manufacturing(NonEmptyList.of(done, task(otherTaskId))))), nextDay)
    run(Command.RemoveManufacturingTask(manufacturingId, otherTaskId), state) match
      case EdomatonResult.Accepted(newState: CompletedOrder, events, _) =>
        newState.data.setOfManufacturing.head.status shouldEqual ManufacturingStatus.Completed
        events.toChain.toList should matchPattern {
          case List(
                ManufacturingTaskRemoved(_, _, _),
                ManufacturingStatusChanged(`manufacturingId`, ManufacturingStatus.Completed, None, _),
                OrderCompleted(_),
              ) =>
        }
      case other => fail(s"Unexpected result: $other")

  it should "keep the completion instant of a completed manufacturing when a task is removed or a completed task corrected later" in:
    val done = ScheduledTask.CompletedTask(taskId, templateTaskId, TaskDuration(8), TaskDuration(8), day)
    val alsoDone = ScheduledTask.CompletedTask(otherTaskId, templateTaskId, TaskDuration(4), TaskDuration(6), day)
    val completed = ScheduledManufacturing.CompletedManufacturing(manufacturing(NonEmptyList.of(done, alsoDone)).info, day, day)
    val open = manufacturing(secondManufacturingId, NonEmptyList.one(task(pendingTaskId)))
    val state = InProgressOrder(orderData(NonEmptyList.of(completed, open)), nextDay)
    List(
      Command.RemoveManufacturingTask(manufacturingId, otherTaskId),
      Command.ChangeTaskExpectedHours(manufacturingId, otherTaskId, TaskDuration(5)),
      Command.SetTaskProgress(manufacturingId, taskId, TaskDuration(9)),
    ).foreach { command =>
      withClue(s"$command: ") {
        run(command, state) match
          case EdomatonResult.Accepted(newState: InProgressOrder, events, _) =>
            events.toChain.toList should have size 1
            newState.data.setOfManufacturing.head match
              case ScheduledManufacturing.CompletedManufacturing(_, startedAt, completedAt) =>
                startedAt shouldEqual day
                completedAt shouldEqual day
              case other => fail(s"Expected a completed manufacturing, got $other")
          case other => fail(s"Unexpected result: $other")
      }
    }

  it should "not complete again, on any later edit, an order reopened with all its work done" in:
    val reopened = run(Command.CompleteTask(manufacturingId, taskId, TaskDuration(8)), InProgressOrder(orderData(), nextDay)) match
      case EdomatonResult.Accepted(completed: CompletedOrder, _, _) =>
        run(Command.Reopen, completed) match
          case EdomatonResult.Accepted(open: InProgressOrder, _, _) => open
          case other => fail(s"Unexpected result: $other")
      case other => fail(s"Unexpected result: $other")
    reopened.data.allManufacturingsCompleted shouldBe true
    run(Command.ChangeManufacturingDescription(manufacturingId, Some("Updated")), reopened) match
      case EdomatonResult.Accepted(_: InProgressOrder, events, _) => events.toChain.toList should have size 1
      case other => fail(s"Unexpected result: $other")

  it should "complete every open manufacturing and task when the order is completed by hand, restoring them on reopening" in:
    val pending = ScheduledTask.PendingTask(pendingTaskId, templateTaskId, TaskDuration(5))
    val started = InProgressTask(otherTaskId, templateTaskId, TaskDuration(8), TaskDuration(3))
    val data = orderData(
      NonEmptyList.of(
        manufacturing(NonEmptyList.of(pending)),
        ScheduledManufacturing.InProgressManufacturing(manufacturing(secondManufacturingId, NonEmptyList.one(started)).info, day),
      ),
    )
    val completed = run(Command.Complete, InProgressOrder(data, nextDay)) match
      case EdomatonResult.Accepted(newState: CompletedOrder, events, _) =>
        events.toChain.toList should matchPattern { case List(OrderCompletedWithWork(_)) => }
        newState.reopenTo shouldEqual Some(data)
        newState.data.allManufacturingsCompleted shouldBe true
        val tasks = newState.data.setOfManufacturing.toList.flatMap(_.info.tasks.toList)
        tasks.foreach(_ shouldBe a[ScheduledTask.CompletedTask])
        tasks.map(task => task.completedDuration.value) shouldEqual List(5, 8)
        newState.data.setOfManufacturing.toList(1) match
          case ScheduledManufacturing.CompletedManufacturing(_, startedAt, _) => startedAt shouldEqual day
          case other => fail(s"Unexpected manufacturing: $other")
        newState
      case other => fail(s"Unexpected result: $other")

    run(Command.Reopen, completed) match
      case EdomatonResult.Accepted(newState: InProgressOrder, _, _) => newState.data shouldEqual data
      case other => fail(s"Unexpected result: $other")

  it should "complete a manufacturing by hand with its pending, started and completed tasks, keeping the order open while others remain" in:
    val pending = ScheduledTask.PendingTask(pendingTaskId, templateTaskId, TaskDuration(5))
    val started = InProgressTask(otherTaskId, templateTaskId, TaskDuration(8), TaskDuration(3))
    val done = ScheduledTask.CompletedTask(taskId, templateTaskId, TaskDuration(4), TaskDuration(6), day)
    val first = ScheduledManufacturing.InProgressManufacturing(manufacturing(NonEmptyList.of(pending, started, done)).info, day)
    val thirdTaskId = ScheduledTaskId(UUID.fromString("00000000-0000-0000-0000-000000000113").nn)
    val data = orderData(NonEmptyList.of(first, manufacturing(secondManufacturingId, NonEmptyList.one(task(thirdTaskId)))))
    val commandTime = DateTimes.at(Instant.parse("2026-06-14T12:00:00Z").nn, ZoneOffset.UTC)

    run(Command.CompleteManufacturing(manufacturingId), InProgressOrder(data, nextDay)) match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        events.toChain.toList shouldEqual List(ManufacturingCompletedWithTasks(manufacturingId, commandTime))
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
        newState.data.setOfManufacturing.head match
          case ScheduledManufacturing.CompletedManufacturing(info, startedAt, completedAt) =>
            startedAt shouldEqual day
            completedAt shouldEqual commandTime
            info.tasks.toList shouldEqual List(
              ScheduledTask.CompletedTask(pendingTaskId, templateTaskId, TaskDuration(5), TaskDuration(5), commandTime),
              ScheduledTask.CompletedTask(otherTaskId, templateTaskId, TaskDuration(8), TaskDuration(8), commandTime),
              done,
            )
          case other => fail(s"Unexpected manufacturing: $other")
        newState.data.setOfManufacturing.toList(1).status shouldEqual ManufacturingStatus.NotStarted
      case other => fail(s"Unexpected result: $other")

  it should "complete the order when the manufacturing completed by hand was its last open one" in:
    val second = ScheduledManufacturing.CompletedManufacturing(
      manufacturing(
        secondManufacturingId,
        NonEmptyList.one(ScheduledTask.CompletedTask(otherTaskId, templateTaskId, TaskDuration(8), TaskDuration(8), day)),
      ).info,
      day,
      day,
    )
    val data =
      orderData(NonEmptyList.of(manufacturing(NonEmptyList.one(ScheduledTask.PendingTask(pendingTaskId, templateTaskId, TaskDuration(5)))), second))
    run(Command.CompleteManufacturing(manufacturingId), SuspendedOrder(data, nextDay, day, None)) match
      case EdomatonResult.Accepted(newState: CompletedOrder, events, notifications) =>
        events.toChain.toList should matchPattern { case List(ManufacturingCompletedWithTasks(`manufacturingId`, _), OrderCompleted(_)) => }
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
        newState.data.allManufacturingsCompleted shouldBe true
        newState.reopenTo shouldBe None
      case other => fail(s"Unexpected result: $other")

  it should "reject completing by hand a manufacturing that is unknown or already completed" in:
    val done = ScheduledManufacturing.CompletedManufacturing(
      manufacturing(NonEmptyList.one(ScheduledTask.CompletedTask(taskId, templateTaskId, TaskDuration(8), TaskDuration(8), day))).info,
      day,
      day,
    )
    val state = InProgressOrder(orderData(NonEmptyList.of(done, manufacturing(secondManufacturingId, NonEmptyList.one(task(otherTaskId))))), nextDay)
    val unknownId = ScheduledManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000199").nn)

    rejectionOf(run(Command.CompleteManufacturing(manufacturingId), state)) shouldEqual List(ManufacturingAlreadyCompleted(manufacturingId))
    rejectionOf(run(Command.CompleteManufacturing(unknownId), state)) shouldEqual List(ManufacturingNotFound(unknownId))

  it should "reject completing a manufacturing by hand in an order that is not editable" in:
    val data = orderData()
    List[Order](NewOrder, CompletedOrder(data, day), DeliveredOrder(data, day, nextDay), CancelledOrder(data, day, None)).foreach { state =>
      rejectionOf(run(Command.CompleteManufacturing(manufacturingId), state)) shouldEqual List(OrderMustBeInProgressOrPaused)
    }

  it should "replay a manual manufacturing completion deterministically, leniently when it no longer applies" in:
    val completedOn = day.plusHours(10).nn
    val events = List(OrderCreated(orderData(), nextDay), ManufacturingCompletedWithTasks(manufacturingId, completedOn))
    def replay = events.foldLeft(Order.initial.validNec[OrderError])((state, event) => state.andThen(Order.transition(event)))

    replay shouldEqual replay
    val replayed = replay.toOption.collect { case order: InProgressOrder => order }
    replayed.map(_.data.setOfManufacturing.head) match
      case Some(ScheduledManufacturing.CompletedManufacturing(info, startedAt, completedAt)) =>
        (startedAt, completedAt) shouldEqual (completedOn, completedOn)
        info.tasks.toList shouldEqual List(ScheduledTask.CompletedTask(taskId, templateTaskId, TaskDuration(8), TaskDuration(8), completedOn))
      case other => fail(s"Unexpected manufacturing: $other")
    // Replaying it again (already completed) or on an unknown manufacturing leaves the order unchanged.
    replayed.foreach { order =>
      Order.transition(ManufacturingCompletedWithTasks(manufacturingId, nextDay))(order).toOption shouldEqual Some(order)
      Order.transition(ManufacturingCompletedWithTasks(secondManufacturingId, nextDay))(order).toOption shouldEqual Some(order)
    }

  it should "replay a completion persisted before manual completions closed the work, without closing it" in:
    val events = List(OrderCreated(orderData(), nextDay), OrderCompleted(day), OrderReactivated(day))
    val replayed = events.foldLeft(Order.initial.validNec[OrderError])((state, event) => state.andThen(Order.transition(event)))
    replayed.toOption shouldEqual Some(InProgressOrder(orderData(), nextDay))

  it should "rebuild the same state on every replay, taking lifecycle timestamps from the events" in:
    val completedOn = day.plusHours(10).nn
    val events = List(OrderCreated(orderData(), nextDay), ManufacturingTaskCompleted(manufacturingId, taskId, TaskDuration(8), Some(completedOn)))
    def replay = events.foldLeft(Order.initial.validNec[OrderError])((state, event) => state.andThen(Order.transition(event)))

    replay shouldEqual replay
    replay.toOption.collect { case order: InProgressOrder => order.data.setOfManufacturing.head } match
      case Some(ScheduledManufacturing.CompletedManufacturing(info, startedAt, completedAt)) =>
        startedAt shouldEqual completedOn
        completedAt shouldEqual completedOn
        info.tasks.head match
          case ScheduledTask.CompletedTask(_, _, _, _, taskCompletedOn) => taskCompletedOn shouldEqual completedOn
          case other => fail(s"Unexpected task: $other")
      case other => fail(s"Unexpected manufacturing: $other")

  it should "fold legacy task events without a timestamp deterministically, using the order creation date" in:
    val legacy = ManufacturingTaskCompleted(manufacturingId, taskId, TaskDuration(8))
    val state = Order.transition(legacy)(InProgressOrder(orderData(), nextDay))

    state.toOption.collect { case order: InProgressOrder => order.data.setOfManufacturing.head } match
      case Some(ScheduledManufacturing.CompletedManufacturing(_, startedAt, completedAt)) =>
        startedAt shouldEqual day
        completedAt shouldEqual day
      case other => fail(s"Unexpected manufacturing: $other")

  it should "replay a stored nested event that no longer applies without failing, leaving the content unchanged" in:
    val order = InProgressOrder(orderData(), nextDay)
    val unknownTaskId: ScheduledTaskId = ScheduledTaskId(UUID.fromString("00000000-0000-0000-0000-000000000110").nn)

    Order.transition(ManufacturingTaskCompleted(manufacturingId, unknownTaskId, TaskDuration(8), None))(order).toOption shouldEqual Some(order)

  it should "replay a stored dependency graph as recorded, without re-validating it under the current rules" in:
    val secondTemplateId: TaskId = TaskId(UUID.fromString("00000000-0000-0000-0000-000000000111").nn)
    val cyclic = ManufacturingDependencies()
      .addTaskDependencies(templateTaskId, Set(secondTemplateId))
      .addTaskDependencies(secondTemplateId, Set(templateTaskId))

    Order.transition(TaskDependenciesChanged(manufacturingId, cyclic, day))(InProgressOrder(orderData(), nextDay)).toOption match
      case Some(replayed: InProgressOrder) =>
        replayed.data.setOfManufacturing.head.info.dependencies.dependenciesOf(templateTaskId) shouldEqual Set(secondTemplateId)
      case other => fail(s"Unexpected replay: $other")

  it should "reject cancelling a completed or delivered order" in:
    val data = orderData()
    List(CompletedOrder(data, nextDay), DeliveredOrder(data, nextDay, nextDay)).foreach { state =>
      run(Command.Cancel(None), state) match
        case EdomatonResult.Rejected(_, reasons) => reasons.toChain.toList shouldEqual List(OrderMustBeInProgressOrPaused)
        case other => fail(s"Unexpected result: $other")
    }

  it should "reject an order whose manufacturings or tasks share an id" in:
    val sameManufacturingTwice = orderData(NonEmptyList.of(manufacturing(), manufacturing(manufacturingId, NonEmptyList.one(task(otherTaskId)))))
    val sameTaskInTwoManufacturings = orderData(NonEmptyList.of(manufacturing(), manufacturing(secondManufacturingId, NonEmptyList.one(task()))))

    rejectionOf(run(Command.Create(sameManufacturingTwice, nextDay), NewOrder)) shouldEqual List(DuplicateManufacturingIds(Set(manufacturingId)))
    rejectionOf(run(Command.Create(sameTaskInTwoManufacturings, nextDay), NewOrder)) shouldEqual List(DuplicateTaskIds(Set(taskId)))

  it should "reject scheduling the same catalog task twice in one manufacturing" in:
    // `task()` and `task(otherTaskId)` are distinct scheduled tasks of the same catalog task (`templateTaskId`).
    val repeated = orderData(NonEmptyList.one(manufacturing(NonEmptyList.of(task(), task(otherTaskId)))))
    val repeatedTask = InProgressTask(otherTaskId, templateTaskId, TaskDuration(8), TaskDuration(0))

    rejectionOf(run(Command.Create(repeated, nextDay), NewOrder)) shouldEqual List(RepeatedCatalogTasks(manufacturingId, Set(templateTaskId)))
    rejectionOf(run(Command.AddManufacturingTask(manufacturingId, repeatedTask, Nil), InProgressOrder(orderData(), nextDay))) shouldEqual
      List(RepeatedCatalogTasks(manufacturingId, Set(templateTaskId)))

  it should "not block other changes to an order that already repeats a catalog task" in:
    val legacy = InProgressOrder(orderData(NonEmptyList.one(manufacturing(NonEmptyList.of(task(), task(otherTaskId))))), nextDay)
    val thirdTaskId: ScheduledTaskId = ScheduledTaskId(UUID.fromString("00000000-0000-0000-0000-000000000112").nn)

    run(Command.AddManufacturing(manufacturing(secondManufacturingId, NonEmptyList.one(task(thirdTaskId)))), legacy) should matchPattern {
      case EdomatonResult.Accepted(_: InProgressOrder, _, _) =>
    }

  it should "reject adding a manufacturing whose id or task ids are already in the order" in:
    val order = InProgressOrder(orderData(), nextDay)

    rejectionOf(run(Command.AddManufacturing(manufacturing(manufacturingId, NonEmptyList.one(task(otherTaskId)))), order)) shouldEqual
      List(DuplicateManufacturingIds(Set(manufacturingId)))
    rejectionOf(run(Command.AddManufacturing(manufacturing(secondManufacturingId, NonEmptyList.one(task()))), order)) shouldEqual
      List(DuplicateTaskIds(Set(taskId)))

  it should "validate an added task: new id, known prerequisites, no cycle" in:
    val secondTemplateId: TaskId = TaskId(UUID.fromString("00000000-0000-0000-0000-00000000010d").nn)
    val unknownTemplateId: TaskId = TaskId(UUID.fromString("00000000-0000-0000-0000-00000000010e").nn)
    val newTask = InProgressTask(otherTaskId, secondTemplateId, TaskDuration(8), TaskDuration(0))
    val order = InProgressOrder(orderData(), nextDay)
    val withDependency = InProgressOrder(
      orderData(
        NonEmptyList.one(
          manufacturing(NonEmptyList.one(task())).withDependencies(
            ManufacturingDependencies().addTaskDependencies(templateTaskId, Set(secondTemplateId)),
          ),
        ),
      ),
      nextDay,
    )

    run(Command.AddManufacturingTask(manufacturingId, newTask, List(templateTaskId)), order) should matchPattern {
      case EdomatonResult.Accepted(_: InProgressOrder, _, _) =>
    }
    rejectionOf(run(Command.AddManufacturingTask(manufacturingId, task(), Nil), order)) shouldEqual List(DuplicateTaskIds(Set(taskId)))
    rejectionOf(run(Command.AddManufacturingTask(manufacturingId, newTask, List(unknownTemplateId)), order)) shouldEqual
      List(UnknownTaskInDependencies(manufacturingId, Set(unknownTemplateId)))
    rejectionOf(run(Command.AddManufacturingTask(manufacturingId, newTask, List(templateTaskId)), withDependency)) should matchPattern {
      case List(TaskDependencyCycle(_, _)) =>
    }

  it should "reject removing an unknown manufacturing or the last one" in:
    val unknownId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.fromString("00000000-0000-0000-0000-00000000010f").nn)

    rejectionOf(run(Command.RemoveManufacturing(unknownId), InProgressOrder(twoManufacturingsData(), nextDay))) shouldEqual
      List(ManufacturingNotFound(unknownId))
    rejectionOf(run(Command.RemoveManufacturing(manufacturingId), InProgressOrder(orderData(), nextDay))) shouldEqual
      List(CannotRemoveLastManufacturing)
    run(Command.RemoveManufacturing(manufacturingId), InProgressOrder(twoManufacturingsData(), nextDay)) match
      case EdomatonResult.Accepted(newState: InProgressOrder, _, _) =>
        newState.data.setOfManufacturing.map(_.info.id).toList shouldEqual List(secondManufacturingId)
      case other => fail(s"Unexpected result: $other")

  it should "reject an order sent to another order's stream" in:
    val message = CommandMessage("message-1", Instant.parse("2026-06-14T12:00:00Z").nn, customerId.toString, Command.Create(orderData(), nextDay))

    rejectionOf(OrderService[Id].execute(RequestContext(message, NewOrder))) shouldEqual List(OrderIdMismatch)

  it should "create an order carrying manufacturing dependencies" in:
    val data = twoManufacturingsData()
      .withDependencies(OrderDependencies.empty.addManufacturingDependencies(secondManufacturingId, Set(manufacturingId)))
    val result = run(Command.Create(data, nextDay), NewOrder)

    result match
      case EdomatonResult.Accepted(newState: InProgressOrder, _, _) =>
        newState.data.dependencies.dependenciesOf(secondManufacturingId) shouldEqual Set(manufacturingId)
      case other => fail(s"Unexpected result: $other")

  private def materialsOf(order: Order, id: ScheduledManufacturingId): List[ScheduledMaterial] =
    order.orderData.toList.flatMap(_.setOfManufacturing.toList).filter(_.info.id == id).flatMap(_.info.materials)

  it should "set the materials of a manufacturing, stamped with the command time, and request a recalculation" in:
    val data = twoManufacturingsData()
    run(Command.SetManufacturingMaterials(manufacturingId, materials), InProgressOrder(data, nextDay)) match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        materialsOf(newState, manufacturingId) shouldEqual materials
        materialsOf(newState, secondManufacturingId) shouldBe empty
        newState.data.materialsCost shouldEqual Amount(7125L)
        events.toChain.toList match
          case List(ManufacturingMaterialsChanged(`manufacturingId`, `materials`, changedOn)) =>
            changedOn.epochMilli shouldEqual Instant.parse("2026-06-14T12:00:00Z").nn.toEpochMilli
          case other => fail(s"Unexpected events: $other")
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
      case other => fail(s"Unexpected result: $other")

  it should "sum the materials cost over every manufacturing of the order" in:
    val withMaterials = twoManufacturingsData().setOfManufacturing.map { manufacturing =>
      if manufacturing.info.id == manufacturingId then manufacturing.withMaterials(materials.take(1))
      else manufacturing.withMaterials(materials.drop(1))
    }
    orderData(withMaterials).materialsCost shouldEqual Amount(7125L)
    orderData().materialsCost shouldEqual Amount.zero

  it should "change the materials of a completed manufacturing without reopening it" in:
    val completed = run(Command.CompleteTask(manufacturingId, taskId, TaskDuration(8)), InProgressOrder(twoManufacturingsData(), nextDay)) match
      case EdomatonResult.Accepted(newState: InProgressOrder, _, _) => newState
      case other => fail(s"Unexpected result: $other")
    val completedManufacturing = completed.data.setOfManufacturing.head
    completedManufacturing shouldBe a[ScheduledManufacturing.CompletedManufacturing]

    run(Command.SetManufacturingMaterials(manufacturingId, materials), completed) match
      case EdomatonResult.Accepted(newState: InProgressOrder, _, _) =>
        newState.data.setOfManufacturing.head shouldEqual completedManufacturing.withMaterials(materials)
        newState.data.setOfManufacturing.head.status shouldEqual ManufacturingStatus.Completed
      case other => fail(s"Unexpected result: $other")

  it should "keep a suspended order suspended when its materials change" in:
    val suspended = SuspendedOrder(orderData(), nextDay, day, None)
    run(Command.SetManufacturingMaterials(manufacturingId, materials), suspended) match
      case EdomatonResult.Accepted(newState: SuspendedOrder, _, _) => materialsOf(newState, manufacturingId) shouldEqual materials
      case other => fail(s"Unexpected result: $other")

  it should "clear the materials of a manufacturing" in:
    val data = orderData(NonEmptyList.one(manufacturing().withMaterials(materials)))
    run(Command.SetManufacturingMaterials(manufacturingId, Nil), InProgressOrder(data, nextDay)) match
      case EdomatonResult.Accepted(newState, _, _) => materialsOf(newState, manufacturingId) shouldBe empty
      case other => fail(s"Unexpected result: $other")

  it should "reject materials listing a material twice or with a zero quantity" in:
    val state = InProgressOrder(orderData(), nextDay)
    val repeated = materials :+ ScheduledMaterial(profile, Quantity(1000L), UnitPrice(185000L))
    rejectionOf(run(Command.SetManufacturingMaterials(manufacturingId, repeated), state)) shouldEqual
      List(DuplicateMaterials(manufacturingId, Set(profile)))
    val unused = List(ScheduledMaterial(glass, Quantity.zero, UnitPrice(125000L)))
    rejectionOf(run(Command.SetManufacturingMaterials(manufacturingId, unused), state)) shouldEqual
      List(NonPositiveMaterialQuantity(manufacturingId, Set(glass)))

  it should "reject materials for a manufacturing that is not in the order" in:
    rejectionOf(run(Command.SetManufacturingMaterials(secondManufacturingId, materials), InProgressOrder(orderData(), nextDay))) shouldEqual
      List(ManufacturingNotFound(secondManufacturingId))

  it should "reject changing the materials of an order that is not in progress or suspended" in:
    val data = orderData()
    List(NewOrder, CompletedOrder(data, nextDay), DeliveredOrder(data, nextDay, nextDay), CancelledOrder(data, nextDay, None)).foreach { state =>
      withClue(state)(
        rejectionOf(run(Command.SetManufacturingMaterials(manufacturingId, materials), state)) shouldEqual List(OrderMustBeInProgressOrPaused),
      )
    }

  it should "create an order, or add a manufacturing, carrying materials" in:
    val data = orderData(NonEmptyList.one(manufacturing().withMaterials(materials)))
    val created = run(Command.Create(data, nextDay), NewOrder) match
      case EdomatonResult.Accepted(newState: InProgressOrder, _, _) => newState
      case other => fail(s"Unexpected result: $other")
    materialsOf(created, manufacturingId) shouldEqual materials

    val added = manufacturing(secondManufacturingId, NonEmptyList.one(task(otherTaskId))).withMaterials(materials.take(1))
    run(Command.AddManufacturing(added), created) match
      case EdomatonResult.Accepted(newState: InProgressOrder, _, _) =>
        materialsOf(newState, secondManufacturingId) shouldEqual materials.take(1)
        newState.data.materialsCost shouldEqual Amount(11750L)
      case other => fail(s"Unexpected result: $other")

  it should "reject creating an order, or adding a manufacturing, with repeated materials" in:
    val repeated = List(materials.head, materials.head)
    rejectionOf(run(Command.Create(orderData(NonEmptyList.one(manufacturing().withMaterials(repeated))), nextDay), NewOrder)) shouldEqual
      List(DuplicateMaterials(manufacturingId, Set(profile)))
    val added = manufacturing(secondManufacturingId, NonEmptyList.one(task(otherTaskId))).withMaterials(repeated)
    rejectionOf(run(Command.AddManufacturing(added), InProgressOrder(orderData(), nextDay))) shouldEqual
      List(DuplicateMaterials(secondManufacturingId, Set(profile)))

  it should "replay a materials change on the same state every time" in:
    val events = List(OrderCreated(orderData(), nextDay), ManufacturingMaterialsChanged(manufacturingId, materials, day))
    val replayed = events.foldLeftM(Order.initial)((state, event) => Order.transition(event)(state).toEither)
    replayed.map(materialsOf(_, manufacturingId)) shouldEqual Right(materials)
    // A stored change for a manufacturing removed since then is skipped, never a replay failure.
    Order
      .transition(ManufacturingMaterialsChanged(secondManufacturingId, materials, day))(InProgressOrder(orderData(), nextDay))
      .isValid shouldBe true
  it should "change the customer delivery date of an active or suspended order, keeping its state and deadline" in:
    val newDate = nextDay.plusDays(5).nn
    run(Command.UpdateDeliveryDate(newDate), InProgressOrder(orderData(), nextDay)) match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        newState.data.deliveryDate shouldEqual newDate
        newState.promisedDeliveryDate shouldEqual nextDay
        events.toChain.toList match
          case List(OrderDeliveryDateChanged(changedTo, changedOn)) =>
            changedTo shouldEqual newDate
            changedOn.epochMilli shouldEqual Instant.parse("2026-06-14T12:00:00Z").nn.toEpochMilli
          case other => fail(s"Unexpected events: $other")
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
      case other => fail(s"Unexpected result: $other")
    run(Command.UpdateDeliveryDate(newDate), SuspendedOrder(orderData(), nextDay, day, None)) match
      case EdomatonResult.Accepted(newState: SuspendedOrder, _, _) =>
        newState.data.deliveryDate shouldEqual newDate
        newState.pausedOn shouldEqual day
      case other => fail(s"Unexpected result: $other")

  it should "reject changing the delivery date of an order that is not in progress or suspended" in:
    val data = orderData()
    List(NewOrder, CompletedOrder(data, nextDay), DeliveredOrder(data, nextDay, nextDay), CancelledOrder(data, nextDay, None)).foreach { state =>
      withClue(state)(rejectionOf(run(Command.UpdateDeliveryDate(day), state)) shouldEqual List(OrderMustBeInProgressOrPaused))
    }

  it should "replay a delivery date change, and reopen a completed order on the new delivery date" in:
    val newDate = nextDay.plusDays(5).nn
    val events = List(OrderCreated(orderData(), nextDay), OrderDeliveryDateChanged(newDate, day), OrderCompleted(day), OrderReactivated(day))
    events.foldLeftM(Order.initial)((state, event) => Order.transition(event)(state).toEither) match
      case Right(order: InProgressOrder) =>
        order.data.deliveryDate shouldEqual newDate
        order.promisedDeliveryDate shouldEqual newDate
      case other => fail(s"Unexpected state: $other")

  /**
   * A ×3 manufacturing, started: an in-progress task (100 min, 40 done), a completed one that overran (50 min, 55 done), a pending one (1 min), and
   * 2.5 m of profile and 2 panes of glass.
   */
  private def tripled(): ScheduledManufacturing =
    ScheduledManufacturing.InProgressManufacturing(
      ScheduledManufacturingInfo(
        manufacturingId,
        "MFG-TEST".refineUnsafe[ManufacturingCode],
        nextDay,
        NonEmptyList.of(
          InProgressTask(taskId, templateTaskId, TaskDuration(100), TaskDuration(40)),
          ScheduledTask
            .CompletedTask(otherTaskId, TaskId(UUID.fromString("00000000-0000-0000-0000-000000000113").nn), TaskDuration(50), TaskDuration(55), day),
          ScheduledTask.PendingTask(pendingTaskId, TaskId(UUID.fromString("00000000-0000-0000-0000-000000000114").nn), TaskDuration(1)),
        ),
        ManufacturingDependencies(),
        materials = materials,
        quantity = 3,
      ),
      day,
    )

  private def onlyManufacturing(order: Order): ScheduledManufacturing =
    order.orderData.map(_.setOfManufacturing.head).getOrElse(fail(s"No manufacturing in $order"))

  it should "rescale a ×1 manufacturing to ×2, doubling its task estimates and materials, and request a recalculation" in:
    val data = orderData(NonEmptyList.one(manufacturing().withMaterials(materials)))
    run(Command.ChangeManufacturingQuantity(manufacturingId, 2, Set.empty), InProgressOrder(data, nextDay)) match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        val rescaled = onlyManufacturing(newState)
        (rescaled.info.quantity: Int) shouldEqual 2
        rescaled.info.tasks.toList.map(_.expectedDuration.value) shouldEqual List(16)
        rescaled.info.materials.map(_.quantity.value) shouldEqual List(5000L, 4000L)
        rescaled.info.materials.map(_.unitPrice) shouldEqual materials.map(_.unitPrice)
        events.toChain.toList match
          case List(ManufacturingQuantityChanged(`manufacturingId`, quantity, taskExpected, rescaledMaterials, _)) =>
            (quantity: Int) shouldEqual 2
            taskExpected shouldEqual Map(taskId -> TaskDuration(16))
            rescaledMaterials shouldEqual rescaled.info.materials
          case other => fail(s"Unexpected events: $other")
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
      case other => fail(s"Unexpected result: $other")

  it should "rescale a ×3 manufacturing to ×1 rounding half up, never below 1, and keep progress and states" in:
    val original = tripled()
    run(
      Command.ChangeManufacturingQuantity(manufacturingId, 1, Set.empty),
      SuspendedOrder(orderData(NonEmptyList.one(original)), nextDay, day, None),
    ) match
      case EdomatonResult.Accepted(newState: SuspendedOrder, _, _) =>
        val rescaled = onlyManufacturing(newState)
        rescaled shouldBe a[ScheduledManufacturing.InProgressManufacturing]
        (rescaled.info.quantity: Int) shouldEqual 1
        // 100 / 3 = 33.3 → 33, 50 / 3 = 16.7 → 17, 1 / 3 = 0.3 → 1 (never below one minute).
        rescaled.info.tasks.toList.map(_.expectedDuration.value) shouldEqual List(33, 17, 1)
        rescaled.info.tasks.toList.map(_.completedDuration.value) shouldEqual original.info.tasks.toList.map(_.completedDuration.value)
        rescaled.info.tasks.toList match
          case List(_: InProgressTask, ScheduledTask.CompletedTask(_, _, _, _, completedOn), _: ScheduledTask.PendingTask) =>
            completedOn shouldEqual day
          case other => fail(s"Unexpected tasks: $other")
        // 2.500 / 3 = 0.8333 → 0.833, 2.000 / 3 = 0.6667 → 0.667.
        rescaled.info.materials.map(_.quantity.value) shouldEqual List(833L, 667L)
      case other => fail(s"Unexpected result: $other")

  it should "round rescaled values half up, at least 1 when positive" in:
    ScheduledManufacturing.rescale(5L, 2, 1) shouldEqual 3L
    ScheduledManufacturing.rescale(7L, 2, 1) shouldEqual 4L
    ScheduledManufacturing.rescale(1L, 999, 1) shouldEqual 1L
    ScheduledManufacturing.rescale(0L, 3, 1) shouldEqual 0L
    ScheduledManufacturing.rescale(2500L, 2, 3) shouldEqual 3750L

  it should "round the rescaled materials counted in whole units up to a whole unit, leaving the others as rescaled" in:
    // 3 pieces and 4 pieces ×2 → ×1: 1.500 → 2 pieces, 2.000 → 2 pieces; 2.500 m of profile → 1.250 m.
    val screws = MaterialId(UUID.fromString("00000000-0000-0000-0000-000000000903").nn)
    val lines = List(
      ScheduledMaterial(glass, Quantity(3000L), UnitPrice(125000L)),
      ScheduledMaterial(screws, Quantity(4000L), UnitPrice(1000L)),
      ScheduledMaterial(profile, Quantity(2500L), UnitPrice(185000L)),
    )
    val doubled = ScheduledManufacturing.NotStartedManufacturing(manufacturing().info.copy(materials = lines, quantity = 2))
    run(
      Command.ChangeManufacturingQuantity(manufacturingId, 1, Set(glass, screws)),
      InProgressOrder(orderData(NonEmptyList.one(doubled)), nextDay),
    ) match
      case EdomatonResult.Accepted(newState, events, _) =>
        materialsOf(newState, manufacturingId).map(_.quantity.value) shouldEqual List(2000L, 2000L, 1250L)
        events.toChain.toList match
          case List(ManufacturingQuantityChanged(_, _, _, stored, _)) => stored.map(_.quantity.value) shouldEqual List(2000L, 2000L, 1250L)
          case other => fail(s"Unexpected events: $other")
      case other => fail(s"Unexpected result: $other")

  it should "round a whole-unit rescale up to a multiple of a unit, at least one unit" in:
    ScheduledManufacturing.rescaleWhole(3000L, 2, 1) shouldEqual 2000L
    ScheduledManufacturing.rescaleWhole(4000L, 2, 1) shouldEqual 2000L
    ScheduledManufacturing.rescaleWhole(1000L, 999, 1) shouldEqual 1000L
    ScheduledManufacturing.rescaleWhole(2000L, 3, 4) shouldEqual 3000L
    ScheduledManufacturing.rescaleWhole(0L, 2, 1) shouldEqual 0L

  it should "reject changing the multiplier of a completed manufacturing, but accept the same multiplier as a no-op" in:
    val completed = ScheduledManufacturing.CompletedManufacturing(tripled().info, day, day)
    val state = InProgressOrder(orderData(NonEmptyList.one(completed)), nextDay)
    rejectionOf(run(Command.ChangeManufacturingQuantity(manufacturingId, 1, Set.empty), state)) shouldEqual
      List(ManufacturingError(ScheduledManufacturingError.CompletedManufacturingQuantityLocked))
    run(Command.ChangeManufacturingQuantity(manufacturingId, 3, Set.empty), state) match
      case EdomatonResult.Indecisive(notifications) => notifications.toList shouldBe empty
      case other => fail(s"Unexpected result: $other")

  it should "rescale a completed manufacturing once reopened, as one request does" in:
    val completed = ScheduledManufacturing.CompletedManufacturing(tripled().info, day, day)
    val reopened = run(
      Command.ChangeManufacturingStatus(manufacturingId, ManufacturingStatus.InProgress, None),
      InProgressOrder(orderData(NonEmptyList.one(completed)), nextDay),
    ) match
      case EdomatonResult.Accepted(newState, _, _) => newState
      case other => fail(s"Unexpected result: $other")
    run(Command.ChangeManufacturingQuantity(manufacturingId, 1, Set.empty), reopened) match
      case EdomatonResult.Accepted(newState, _, _) =>
        val rescaled = onlyManufacturing(newState)
        rescaled.status shouldEqual ManufacturingStatus.InProgress
        (rescaled.info.quantity: Int) shouldEqual 1
        rescaled.info.tasks.toList.map(_.expectedDuration.value) shouldEqual List(33, 17, 1)
      case other => fail(s"Unexpected result: $other")

  it should "accept the same multiplier as a no-op, with no event and no recalculation" in:
    val state = SuspendedOrder(orderData(NonEmptyList.one(tripled())), nextDay, day, None)
    run(Command.ChangeManufacturingQuantity(manufacturingId, 3, Set.empty), state) match
      case EdomatonResult.Indecisive(notifications) => notifications.toList shouldBe empty
      case other => fail(s"Unexpected result: $other")

  it should "reject rescaling an unknown manufacturing, or one of an order that is not in progress or suspended" in:
    rejectionOf(run(Command.ChangeManufacturingQuantity(secondManufacturingId, 2, Set.empty), InProgressOrder(orderData(), nextDay))) shouldEqual
      List(ManufacturingNotFound(secondManufacturingId))
    rejectionOf(run(Command.ChangeManufacturingQuantity(manufacturingId, 2, Set.empty), CompletedOrder(orderData(), nextDay))) shouldEqual
      List(OrderMustBeInProgressOrPaused)

  it should "reject a rescale taking a value out of its range" in:
    val huge = List(ScheduledMaterial(profile, Quantity(1000000000000L), UnitPrice(1L)))
    val data = orderData(NonEmptyList.one(manufacturing().withMaterials(huge)))
    rejectionOf(run(Command.ChangeManufacturingQuantity(manufacturingId, 2, Set.empty), InProgressOrder(data, nextDay))) shouldEqual
      List(ManufacturingError(ScheduledManufacturingError.RescaleOutOfRange))

  it should "replay a multiplier change from the stored values, never recomputing them" in:
    def stored(id: ScheduledManufacturingId) = ManufacturingQuantityChanged(id, 2, Map(taskId -> TaskDuration(99)), materials.take(1), day)
    val events = List(OrderCreated(orderData(), nextDay), stored(manufacturingId))
    def replay = events.foldLeftM(Order.initial)((state, event) => Order.transition(event)(state).toEither)
    replay shouldEqual replay
    replay.map(onlyManufacturing) match
      case Right(rescaled) =>
        (rescaled.info.quantity: Int) shouldEqual 2
        rescaled.info.tasks.toList.map(_.expectedDuration.value) shouldEqual List(99)
        rescaled.info.tasks.toList.map(_.completedDuration.value) shouldEqual List(0)
        rescaled.info.materials shouldEqual materials.take(1)
      case other => fail(s"Unexpected replay: $other")
    // A stored change for a manufacturing removed since then is skipped, never a replay failure.
    Order.transition(stored(secondManufacturingId))(InProgressOrder(orderData(), nextDay)).isValid shouldBe true
end OrderServiceTest
