package io.github.nicolasfara.rstmanager.work.domain.order

import java.time.{ Instant, ZoneOffset, ZonedDateTime }
import java.util.UUID

import io.github.nicolasfara.rstmanager.customer.domain.CustomerId
import io.github.nicolasfara.rstmanager.time.DateTimes
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.{ ManufacturingCode, ManufacturingDependencies }
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.*
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.ScheduledManufacturing.*
import io.github.nicolasfara.rstmanager.work.domain.order.Order.*
import io.github.nicolasfara.rstmanager.work.domain.order.OrderError.*
import io.github.nicolasfara.rstmanager.work.domain.order.OrderService.{ Command, Notification }
import io.github.nicolasfara.rstmanager.work.domain.order.events.OrderEvent
import io.github.nicolasfara.rstmanager.work.domain.order.events.OrderEvent.*
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTask, ScheduledTaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTask.*

import cats.Id
import cats.data.NonEmptyList
import cats.syntax.all.*
import edomata.core.{ CommandMessage, EdomatonResult, RequestContext }
import edomata.syntax.all.*
import io.github.iltotore.iron.*
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

/** Completing a task by hand together with its transitive prerequisites ([[Order.completeTaskWithDependencies]]). */
class OrderTaskCompletionTest extends AnyFlatSpecLike:
  private val day: ZonedDateTime = ZonedDateTime.parse("2026-06-15T00:00:00Z")
  private val nextDay: ZonedDateTime = day.plusDays(1).nn
  private val commandTime: ZonedDateTime = DateTimes.at(Instant.parse("2026-06-14T12:00:00Z").nn, ZoneOffset.UTC)
  private val orderId: OrderId = OrderId(uuid(0x101))
  private val manufacturingId: ScheduledManufacturingId = ScheduledManufacturingId(uuid(0x103))
  private val secondManufacturingId: ScheduledManufacturingId = ScheduledManufacturingId(uuid(0x108))

  // Catalog tasks (the nodes of the dependency graph) and the scheduled tasks of the manufacturing, one per catalog task.
  private val catalogA: TaskId = TaskId(uuid(0x201))
  private val catalogB: TaskId = TaskId(uuid(0x202))
  private val catalogC: TaskId = TaskId(uuid(0x203))
  private val catalogD: TaskId = TaskId(uuid(0x204))
  private val catalogE: TaskId = TaskId(uuid(0x205))
  private val idA: ScheduledTaskId = ScheduledTaskId(uuid(0x301))
  private val idB: ScheduledTaskId = ScheduledTaskId(uuid(0x302))
  private val idC: ScheduledTaskId = ScheduledTaskId(uuid(0x303))
  private val idD: ScheduledTaskId = ScheduledTaskId(uuid(0x304))
  private val idE: ScheduledTaskId = ScheduledTaskId(uuid(0x305))
  private val otherId: ScheduledTaskId = ScheduledTaskId(uuid(0x306))

  private val pendingA = PendingTask(idA, catalogA, TaskDuration(5))
  private val startedB = InProgressTask(idB, catalogB, TaskDuration(8), TaskDuration(3))
  private val pendingC = PendingTask(idC, catalogC, TaskDuration(4))
  private val pendingD = PendingTask(idD, catalogD, TaskDuration(6))
  private val pendingE = PendingTask(idE, catalogE, TaskDuration(2))

  private def uuid(n: Int): UUID = UUID.fromString(f"00000000-0000-0000-0000-$n%012x").nn

  /** C depends on B, B on A. */
  private val chain = ManufacturingDependencies().addTaskDependencies(catalogC, Set(catalogB)).addTaskDependencies(catalogB, Set(catalogA))

  /** D depends on B and C, both depending on A; E depends on A too (a branch D does not need). */
  private val diamond = ManufacturingDependencies()
    .addTaskDependencies(catalogD, Set(catalogB, catalogC))
    .addTaskDependencies(catalogB, Set(catalogA))
    .addTaskDependencies(catalogC, Set(catalogA))
    .addTaskDependencies(catalogE, Set(catalogA))

  private def manufacturing(
      id: ScheduledManufacturingId,
      tasks: NonEmptyList[ScheduledTask],
      dependencies: ManufacturingDependencies,
  ): ScheduledManufacturing =
    NotStartedManufacturing(ScheduledManufacturingInfo(id, "MFG-TEST".refineUnsafe[ManufacturingCode], nextDay, tasks, dependencies))

  private def orderData(manufacturings: NonEmptyList[ScheduledManufacturing]): OrderData =
    OrderData(orderId, "ORD-101".refineUnsafe[OrderNumber], CustomerId(uuid(0x102)), day, nextDay, OrderPriority.Normal, manufacturings)

  /** An order with the given manufacturing and a second, still open one. */
  private def withOpenSibling(first: ScheduledManufacturing): InProgressOrder =
    val sibling = manufacturing(secondManufacturingId, NonEmptyList.one(PendingTask(otherId, catalogA, TaskDuration(1))), ManufacturingDependencies())
    InProgressOrder(orderData(NonEmptyList.of(first, sibling)), nextDay)

  private def run(command: Command, state: Order): EdomatonResult[Order, OrderEvent, OrderError, Notification] =
    OrderService[Id].execute(RequestContext(CommandMessage("message-1", Instant.parse("2026-06-14T12:00:00Z").nn, orderId.toString, command), state))

  private def complete(taskId: ScheduledTaskId, state: Order) = run(Command.CompleteTaskWithDependencies(manufacturingId, taskId), state)

  private def rejectionOf(result: EdomatonResult[Order, OrderEvent, OrderError, Notification]): List[OrderError] = result match
    case EdomatonResult.Rejected(_, reasons) => reasons.toChain.toList
    case other => fail(s"Expected a rejection, got: $other")

  private def manufacturingOf(order: Order, id: ScheduledManufacturingId): ScheduledManufacturing =
    order.orderData.flatMap(_.setOfManufacturing.find(_.info.id == id)).getOrElse(fail(s"No manufacturing $id"))

  private def tasksOf(order: Order): Map[ScheduledTaskId, ScheduledTask] =
    manufacturingOf(order, manufacturingId).info.tasks.toList.map(task => task.id -> task).toMap

  private def replay(events: List[OrderEvent]) =
    events.foldLeft(Order.initial.validNec[OrderError])((state, event) => state.andThen(Order.transition(event)))

  "Completing a task with its dependencies" should "close the whole chain A → B → C when C is completed, at the command time" in:
    val state = withOpenSibling(manufacturing(manufacturingId, NonEmptyList.of(pendingA, startedB, pendingC), chain))
    complete(idC, state) match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, notifications) =>
        events.toChain.toList shouldEqual List(ManufacturingTasksCompleted(manufacturingId, NonEmptyList.of(idA, idB, idC), commandTime))
        notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
        tasksOf(newState) shouldEqual Map(
          idA -> CompletedTask(idA, catalogA, TaskDuration(5), TaskDuration(5), commandTime),
          idB -> CompletedTask(idB, catalogB, TaskDuration(8), TaskDuration(8), commandTime),
          idC -> CompletedTask(idC, catalogC, TaskDuration(4), TaskDuration(4), commandTime),
        )
        manufacturingOf(newState, manufacturingId) shouldBe a[CompletedManufacturing]
        manufacturingOf(newState, secondManufacturingId).status shouldEqual ManufacturingStatus.NotStarted
      case other => fail(s"Unexpected result: $other")

  it should "close only the prerequisites of a middle task, leaving its dependants open" in:
    val state = withOpenSibling(manufacturing(manufacturingId, NonEmptyList.of(pendingA, startedB, pendingC), chain))
    complete(idB, state) match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, _) =>
        events.toChain.toList shouldEqual List(ManufacturingTasksCompleted(manufacturingId, NonEmptyList.of(idA, idB), commandTime))
        tasksOf(newState)(idC) shouldEqual pendingC
        manufacturingOf(newState, manufacturingId) shouldEqual
          InProgressManufacturing(manufacturingOf(newState, manufacturingId).info, commandTime)
      case other => fail(s"Unexpected result: $other")

  it should "close every path of a diamond once, leaving an unrelated branch untouched" in:
    val state = withOpenSibling(manufacturing(manufacturingId, NonEmptyList.of(pendingA, startedB, pendingC, pendingD, pendingE), diamond))
    complete(idD, state) match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, _) =>
        events.toChain.toList shouldEqual List(ManufacturingTasksCompleted(manufacturingId, NonEmptyList.of(idA, idB, idC, idD), commandTime))
        List(idA, idB, idC, idD).map(tasksOf(newState)(_).isCompleted) shouldEqual List(true, true, true, true)
        tasksOf(newState)(idE) shouldEqual pendingE
        manufacturingOf(newState, manufacturingId).status shouldEqual ManufacturingStatus.InProgress
      case other => fail(s"Unexpected result: $other")

  it should "leave already completed prerequisites as they were" in:
    val doneA = CompletedTask(idA, catalogA, TaskDuration(5), TaskDuration(7), day)
    val state = withOpenSibling(manufacturing(manufacturingId, NonEmptyList.of(doneA, startedB, pendingC), chain))
    complete(idC, state) match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, _) =>
        events.toChain.toList shouldEqual List(ManufacturingTasksCompleted(manufacturingId, NonEmptyList.of(idB, idC), commandTime))
        tasksOf(newState)(idA) shouldEqual doneA
        tasksOf(newState)(idC) shouldEqual CompletedTask(idC, catalogC, TaskDuration(4), TaskDuration(4), commandTime)
      case other => fail(s"Unexpected result: $other")

  it should "complete a task without prerequisites alone, keeping recorded work beyond its estimate" in:
    val overrun = InProgressTask(idB, catalogB, TaskDuration(8), TaskDuration(10))
    val state = withOpenSibling(manufacturing(manufacturingId, NonEmptyList.of(pendingA, overrun), ManufacturingDependencies()))
    complete(idB, state) match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, _) =>
        events.toChain.toList shouldEqual List(ManufacturingTasksCompleted(manufacturingId, NonEmptyList.one(idB), commandTime))
        tasksOf(newState)(idB) shouldEqual CompletedTask(idB, catalogB, TaskDuration(8), TaskDuration(10), commandTime)
        tasksOf(newState)(idA) shouldEqual pendingA
      case other => fail(s"Unexpected result: $other")

  it should "complete the manufacturing, keeping the order open while another manufacturing is open" in:
    val state = withOpenSibling(manufacturing(manufacturingId, NonEmptyList.of(pendingA, startedB, pendingC), chain))
    complete(idC, state) match
      case EdomatonResult.Accepted(newState: InProgressOrder, events, _) =>
        events.toChain.toList should have size 1
        manufacturingOf(newState, manufacturingId) shouldEqual
          CompletedManufacturing(manufacturingOf(newState, manufacturingId).info, commandTime, commandTime)
      case other => fail(s"Unexpected result: $other")

  it should "complete the order too when it closes the last open work, also in a suspended order" in:
    val data = orderData(NonEmptyList.one(manufacturing(manufacturingId, NonEmptyList.of(pendingA, startedB, pendingC), chain)))
    List[Order](InProgressOrder(data, nextDay), SuspendedOrder(data, nextDay, day, None)).foreach { state =>
      complete(idC, state) match
        case EdomatonResult.Accepted(newState: CompletedOrder, events, notifications) =>
          events.toChain.toList shouldEqual
            List(ManufacturingTasksCompleted(manufacturingId, NonEmptyList.of(idA, idB, idC), commandTime), OrderCompleted(commandTime))
          notifications.toList shouldEqual List(Notification.SchedulingRecalculationRequested(orderId))
          newState.data.allManufacturingsCompleted shouldBe true
          newState.reopenTo shouldBe None
        case other => fail(s"Unexpected result: $other")
    }

  it should "reject an unknown manufacturing or task, and a task already completed" in:
    val doneC = CompletedTask(idC, catalogC, TaskDuration(4), TaskDuration(4), day)
    val state = withOpenSibling(manufacturing(manufacturingId, NonEmptyList.of(pendingA, startedB, doneC), chain))
    val unknownManufacturing = ScheduledManufacturingId(uuid(0x199))
    val unknownTask = ScheduledTaskId(uuid(0x399))

    rejectionOf(complete(idC, state)) shouldEqual List(TaskAlreadyCompleted(manufacturingId, idC))
    rejectionOf(complete(unknownTask, state)) shouldEqual List(ManufacturingError(ScheduledManufacturingError.TaskIdNotFound(unknownTask)))
    // A task of another manufacturing is unknown in this one.
    rejectionOf(complete(otherId, state)) shouldEqual List(ManufacturingError(ScheduledManufacturingError.TaskIdNotFound(otherId)))
    rejectionOf(run(Command.CompleteTaskWithDependencies(unknownManufacturing, idA), state)) shouldEqual List(
      ManufacturingNotFound(unknownManufacturing),
    )

  it should "reject an order that is not editable" in:
    val data = orderData(NonEmptyList.one(manufacturing(manufacturingId, NonEmptyList.of(pendingA, startedB, pendingC), chain)))
    List[Order](NewOrder, CompletedOrder(data, day), DeliveredOrder(data, day, nextDay), CancelledOrder(data, day, None)).foreach { state =>
      rejectionOf(complete(idC, state)) shouldEqual List(OrderMustBeInProgressOrPaused)
    }

  it should "replay to the decided state, closing exactly the recorded tasks without walking the graph again" in:
    val data = orderData(NonEmptyList.one(manufacturing(manufacturingId, NonEmptyList.of(pendingA, startedB, pendingC, pendingD, pendingE), diamond)))
    complete(idD, InProgressOrder(data, nextDay)) match
      case EdomatonResult.Accepted(decided, events, _) =>
        val history = OrderCreated(data, nextDay) :: events.toChain.toList
        replay(history) shouldEqual replay(history)
        replay(history).toOption shouldEqual Some(decided)
      case other => fail(s"Unexpected result: $other")
    // The fold applies the recorded ids only: an event naming C alone closes C, even though C depends on A.
    replay(List(OrderCreated(data, nextDay), ManufacturingTasksCompleted(manufacturingId, NonEmptyList.one(idC), nextDay))).toOption
      .map(tasksOf(_).filter(_._2.isCompleted).keySet) shouldEqual Some(Set(idC))

  it should "replay leniently: unknown or already completed ids, or an unknown manufacturing, leave the order unchanged" in:
    val doneA = CompletedTask(idA, catalogA, TaskDuration(5), TaskDuration(7), day)
    val state = withOpenSibling(manufacturing(manufacturingId, NonEmptyList.of(doneA, startedB, pendingC), chain))
    Order
      .transition(ManufacturingTasksCompleted(manufacturingId, NonEmptyList.of(idA, ScheduledTaskId(uuid(0x399))), nextDay))(state)
      .toOption shouldEqual
      Some(state)
    Order.transition(ManufacturingTasksCompleted(ScheduledManufacturingId(uuid(0x199)), NonEmptyList.one(idB), nextDay))(state).toOption shouldEqual
      Some(state)
    // Known open ids among unknown ones are still closed.
    Order
      .transition(ManufacturingTasksCompleted(manufacturingId, NonEmptyList.of(ScheduledTaskId(uuid(0x399)), idB), nextDay))(state)
      .toOption
      .map(tasksOf(_)(idB)) shouldEqual Some(CompletedTask(idB, catalogB, TaskDuration(8), TaskDuration(8), nextDay))

  "The task dependency graph" should "give every transitive prerequisite of a task, never the task itself, also on a cycle" in:
    chain.transitiveDependenciesOf(catalogC) shouldEqual Set(catalogA, catalogB)
    chain.transitiveDependenciesOf(catalogA) shouldEqual Set.empty
    diamond.transitiveDependenciesOf(catalogD) shouldEqual Set(catalogA, catalogB, catalogC)
    ManufacturingDependencies()
      .addTaskDependencies(catalogA, Set(catalogB))
      .addTaskDependencies(catalogB, Set(catalogA))
      .transitiveDependenciesOf(catalogA) shouldEqual Set(catalogB)
end OrderTaskCompletionTest
