package io.github.nicolasfara.rstmanager.work.domain.order

import java.time.{ ZoneOffset, ZonedDateTime }

import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.time.DateTimes
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingDependencies
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.{
  ManufacturingQuantity,
  ManufacturingStatus,
  ScheduledManufacturing,
  ScheduledManufacturingId,
  ScheduledMaterial,
}
import io.github.nicolasfara.rstmanager.work.domain.order.events.OrderEvent
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTask, ScheduledTaskId }

import cats.Monad
import edomata.core.Decision
import io.github.iltotore.iron.*

/** Edomata service for the event-sourced `Order` aggregate. */
object OrderService extends Order.Service[OrderService.Command, OrderService.Notification]:
  enum Command derives CanEqual:
    case Create(data: OrderData, promisedDeliveryDate: ZonedDateTime)
    case Suspend(reason: Option[String :| SuspensionReason])
    case Reactivate
    case Complete
    case Deliver
    case Cancel(reason: Option[String :| CancellationReason])
    case UpdatePromisedDeliveryDate(newPromisedDeliveryDate: ZonedDateTime)
    case Reopen
    case ChangePriority(newPriority: OrderPriority)
    case ChangeDescription(newDescription: Option[String])
    case AddManufacturing(manufacturing: ScheduledManufacturing)
    case RemoveManufacturing(manufacturingId: ScheduledManufacturingId)
    case ChangeManufacturingDescription(manufacturingId: ScheduledManufacturingId, newDescription: Option[String])
    case ChangeManufacturingCompletionDate(manufacturingId: ScheduledManufacturingId, newCompletionDate: ZonedDateTime)
    case SetPreferredEmployee(manufacturingId: ScheduledManufacturingId, employeeId: Option[EmployeeId])
    case SetTaskPreferredEmployee(manufacturingId: ScheduledManufacturingId, taskId: ScheduledTaskId, employeeId: Option[EmployeeId])
    case ChangeManufacturingStatus(manufacturingId: ScheduledManufacturingId, newStatus: ManufacturingStatus, reason: Option[String])

    /** Completes a manufacturing by hand together with every task still open. */
    case CompleteManufacturing(manufacturingId: ScheduledManufacturingId)

    /** Completes a task by hand together with every open task it depends on, directly or transitively. */
    case CompleteTaskWithDependencies(manufacturingId: ScheduledManufacturingId, taskId: ScheduledTaskId)
    case AddManufacturingTask(
        manufacturingId: ScheduledManufacturingId,
        task: ScheduledTask,
        dependsOn: List[TaskId],
        preferredEmployeeId: Option[EmployeeId] = None,
    )
    case RemoveManufacturingTask(manufacturingId: ScheduledManufacturingId, taskId: ScheduledTaskId)
    case SetTaskProgress(manufacturingId: ScheduledManufacturingId, taskId: ScheduledTaskId, completedDuration: TaskDuration)
    case ChangeTaskExpectedHours(manufacturingId: ScheduledManufacturingId, taskId: ScheduledTaskId, expectedDuration: TaskDuration)
    case CompleteTask(manufacturingId: ScheduledManufacturingId, taskId: ScheduledTaskId, withDuration: TaskDuration)
    case RevertTask(manufacturingId: ScheduledManufacturingId, taskId: ScheduledTaskId)
    case ChangeManufacturingDependencies(dependencies: OrderDependencies)
    case ChangeTaskDependencies(manufacturingId: ScheduledManufacturingId, dependencies: ManufacturingDependencies)
    case SetManufacturingMaterials(manufacturingId: ScheduledManufacturingId, materials: List[ScheduledMaterial])
    case UpdateDeliveryDate(newDeliveryDate: ZonedDateTime)

    /** `wholeUnitMaterials`: the materials of the manufacturing counted in whole units (pieces, packs), rounded up to a whole unit when rescaled. */
    case ChangeManufacturingQuantity(
        manufacturingId: ScheduledManufacturingId,
        newQuantity: Int :| ManufacturingQuantity,
        wholeUnitMaterials: Set[MaterialId],
    )
  end Command

  enum Notification derives CanEqual:
    case SchedulingRecalculationRequested(orderId: OrderId)

  def apply[F[_]: Monad]: App[F, Unit] = App.router {
    case command @ Command.Create(data, _) =>
      mustTargetOwnStream(data.id) >> decideAt(decisionFor(command)).flatMap(publishSchedulingRecalculation)
    // Rescales the task estimates (planning) and the materials (warehouse consumption): both react to the same notification. The same multiplier
    // changes nothing, so it requests no recalculation either.
    case command: Command.ChangeManufacturingQuantity =>
      App.state.flatMap { before =>
        decideAt(decisionFor(command)).flatMap(after => if after == before then App.unit else publishSchedulingRecalculation(after))
      }
    // Every other change requests a recalculation. Materials do not change the schedule, but the same notification is what the warehouse
    // consumption reconciliation reacts to.
    case command => decideAt(decisionFor(command)).flatMap(publishSchedulingRecalculation)
  }

  /** The decision a command takes on the current order at the instant `now` the command was issued. */
  private def decisionFor(command: Command): (Order, ZonedDateTime) => Decision[OrderError, OrderEvent, Order] = command match
    case Command.Create(data, promisedDeliveryDate) => (order, _) => order.create(data, promisedDeliveryDate)
    case Command.Suspend(reason) => _.suspend(reason, _)
    case Command.Reactivate => _.reactivate(_)
    case Command.Complete => _.complete(_)
    case Command.Deliver => _.deliver(_)
    case Command.Cancel(reason) => _.cancel(reason, _)
    case Command.UpdatePromisedDeliveryDate(newPromisedDeliveryDate) => _.updatePromisedDeliveryDate(newPromisedDeliveryDate, _)
    case Command.Reopen => _.reopen(_)
    case Command.ChangePriority(newPriority) => _.changePriority(newPriority, _)
    case Command.ChangeDescription(newDescription) => _.changeDescription(newDescription, _)
    case Command.AddManufacturing(manufacturing) => _.addManufacturing(manufacturing, _)
    case Command.RemoveManufacturing(manufacturingId) => _.removeManufacturing(manufacturingId, _)
    case Command.ChangeManufacturingDescription(manufacturingId, newDescription) =>
      _.changeManufacturingDescription(manufacturingId, newDescription, _)
    case Command.ChangeManufacturingCompletionDate(manufacturingId, newCompletionDate) =>
      _.changeManufacturingCompletionDate(manufacturingId, newCompletionDate, _)
    case Command.SetPreferredEmployee(manufacturingId, employeeId) => _.changeManufacturingPreferredEmployee(manufacturingId, employeeId, _)
    case Command.SetTaskPreferredEmployee(manufacturingId, taskId, employeeId) =>
      _.changeTaskPreferredEmployee(manufacturingId, taskId, employeeId, _)
    case Command.ChangeManufacturingStatus(manufacturingId, newStatus, reason) => _.changeManufacturingStatus(manufacturingId, newStatus, reason, _)
    case Command.CompleteManufacturing(manufacturingId) => _.completeManufacturing(manufacturingId, _)
    case Command.CompleteTaskWithDependencies(manufacturingId, taskId) => _.completeTaskWithDependencies(manufacturingId, taskId, _)
    case Command.AddManufacturingTask(manufacturingId, task, dependsOn, preferredEmployeeId) =>
      _.addManufacturingTask(manufacturingId, task, dependsOn, preferredEmployeeId, _)
    case Command.RemoveManufacturingTask(manufacturingId, taskId) => _.removeManufacturingTask(manufacturingId, taskId, _)
    case Command.SetTaskProgress(manufacturingId, taskId, completedDuration) => _.setTaskProgress(manufacturingId, taskId, completedDuration, _)
    case Command.ChangeTaskExpectedHours(manufacturingId, taskId, expectedDuration) =>
      _.changeTaskExpectedDuration(manufacturingId, taskId, expectedDuration, _)
    case Command.CompleteTask(manufacturingId, taskId, withDuration) => _.completeTask(manufacturingId, taskId, withDuration, _)
    case Command.RevertTask(manufacturingId, taskId) => _.revertTask(manufacturingId, taskId, _)
    case Command.ChangeManufacturingDependencies(dependencies) => _.changeManufacturingDependencies(dependencies, _)
    case Command.ChangeTaskDependencies(manufacturingId, dependencies) => _.changeTaskDependencies(manufacturingId, dependencies, _)
    case Command.SetManufacturingMaterials(manufacturingId, materials) => _.changeManufacturingMaterials(manufacturingId, materials, _)
    case Command.UpdateDeliveryDate(newDeliveryDate) => _.updateDeliveryDate(newDeliveryDate, _)
    case Command.ChangeManufacturingQuantity(manufacturingId, newQuantity, wholeUnitMaterials) =>
      _.changeManufacturingQuantity(manufacturingId, newQuantity, wholeUnitMaterials, _)
  end decisionFor

  /** Decides on the current state at the instant the command was issued, so events never read the clock. */
  private def decideAt[F[_]: Monad](decision: (Order, ZonedDateTime) => Decision[OrderError, OrderEvent, Order]): App[F, Order] =
    App.read.flatMap(context => App.decide(decision(context.state, DateTimes.at(context.command.time, ZoneOffset.UTC))))

  /** Rejects a command whose order belongs to another stream, so the stream id and the stored order id always agree. */
  private def mustTargetOwnStream[F[_]: Monad](orderId: OrderId): App[F, Unit] =
    App.aggregateId.flatMap(streamId => if streamId == orderId.toString then App.unit else App.reject(OrderError.OrderIdMismatch))

  /** Requests a planning recalculation for the order just changed, identified from its own state rather than by parsing the stream id. */
  private def publishSchedulingRecalculation[F[_]: Monad](order: Order): App[F, Unit] =
    order.orderData.fold(App.unit)(data => App.publish(Notification.SchedulingRecalculationRequested(data.id)))
end OrderService
