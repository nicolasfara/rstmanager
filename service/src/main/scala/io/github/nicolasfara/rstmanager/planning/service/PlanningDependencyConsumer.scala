package io.github.nicolasfara.rstmanager.planning.service

import java.nio.charset.StandardCharsets
import java.util.UUID

import io.github.nicolasfara.rstmanager.hr.domain.EmployeeService
import io.github.nicolasfara.rstmanager.hr.domain.calendar.CompanyCalendarService
import io.github.nicolasfara.rstmanager.hr.service.{ CompanyCalendarApp, EmployeeApp }
import io.github.nicolasfara.rstmanager.planning.PlanningTrigger
import io.github.nicolasfara.rstmanager.service.outbox.OutboxRelay
import io.github.nicolasfara.rstmanager.warehouse.service.WarehouseConsumptionReconciler
import io.github.nicolasfara.rstmanager.work.domain.order.{ OrderId, OrderService }
import io.github.nicolasfara.rstmanager.work.service.OrderApp

import cats.data.NonEmptyList
import cats.effect.{ IO, Resource }
import cats.syntax.all.*
import edomata.backend.OutboxItem
import fs2.Stream
import org.typelevel.log4cats.slf4j.Slf4jLogger

/**
 * Bridges edomata outbox notifications from planning dependencies into planning recalculation commands, and order notifications into the warehouse
 * consumption reconciliation.
 *
 * Each outbox is relayed by an [[OutboxRelay]], a batch of pending notifications at a time, so the reactions coalesce: a batch of order notifications
 * (a request sending several commands, changes piling up while a recalculation runs) recalculates the planning once and reconciles each order it
 * names once. A relay reads its outbox and then marks what it read as sent, so a backend can have one relay only: the order notifications therefore
 * go to every reaction from here (planning, then warehouse). Each reaction is isolated: a failure is logged and stops neither the other reactions nor
 * the relay (the batch is still marked as sent; the daily consolidations recover what a failed reaction missed).
 */
object PlanningDependencyConsumer:
  private val logger = Slf4jLogger.getLogger[IO]

  /** The pending notifications a relay hands over at once, in outbox order. */
  type Batch[N] = NonEmptyList[OutboxItem[N]]

  def resource(
      orders: OrderApp.Store,
      employees: EmployeeApp.Store,
      calendar: CompanyCalendarApp.Store,
      recalculator: PlanningRecalculator,
      warehouse: WarehouseConsumptionReconciler,
  ): Resource[IO, Unit] =
    val backoff = OutboxRelay.defaultBackoff
    val relays = List(
      OutboxRelay("orders", orders.entity.outbox, orders.entity.updates.outbox, backoff)(orderReactions(recalculator, warehouse)),
      OutboxRelay("employees", employees.entity.outbox, employees.entity.updates.outbox, backoff)(employeeReactions(recalculator)),
      OutboxRelay("company-calendar", calendar.entity.outbox, calendar.entity.updates.outbox, backoff)(calendarReactions(recalculator)),
    )
    Stream.emits(relays).parJoinUnbounded.compile.drain.background.void

  /**
   * The reactions to a batch of order notifications: one planning recalculation for the whole batch, then the warehouse reconciliation of its orders.
   */
  private[service] def orderReactions(
      recalculator: PlanningRecalculator,
      warehouse: WarehouseConsumptionReconciler,
  ): Batch[OrderService.Notification] => IO[Unit] =
    batch =>
      isolated("planning", batch)(recalculator.recalculate(orderCause(batch.last)).void) >>
        isolated("warehouse", batch)(warehouse.reconcileOrders(orderIds(batch)).void)

  /** The reaction to a batch of employee notifications: one workforce recalculation. */
  private[service] def employeeReactions(recalculator: PlanningRecalculator): Batch[EmployeeService.Notification] => IO[Unit] =
    batch => isolated("planning", batch)(recalculator.recalculate(employeeCause(batch.last)).void)

  /** The reaction to a batch of company calendar notifications: one workforce recalculation. */
  private[service] def calendarReactions(recalculator: PlanningRecalculator): Batch[CompanyCalendarService.Notification] => IO[Unit] =
    batch => isolated("planning", batch)(recalculator.recalculate(calendarCause(batch.last)).void)

  /** The orders a batch of order notifications names, each once, in the order of their first notification. */
  private[service] def orderIds(batch: Batch[OrderService.Notification]): List[OrderId] =
    batch.toList
      .map(_.data match
        case OrderService.Notification.SchedulingRecalculationRequested(orderId) => orderId)
      .distinct

  /** Runs one reaction to `batch`; a failure is logged and never fails the relay. */
  private[service] def isolated[N](name: String, batch: Batch[N])(reaction: IO[Unit]): IO[Unit] =
    reaction.handleErrorWith { error =>
      val items =
        s"${batch.head.streamId}#${batch.head.seqNr}" + (if batch.tail.isEmpty then "" else s" … ${batch.last.streamId}#${batch.last.seqNr}")
      logger.error(error)(s"The $name reaction to outbox items $items failed; the consumer goes on.")
    }

  private[service] def orderCause(item: OutboxItem[OrderService.Notification]): PlanningRecalculationCause =
    item.data match
      case OrderService.Notification.SchedulingRecalculationRequested(orderId) =>
        outboxCause("orders", item, PlanningTrigger.OrderChanged(orderId))

  private[service] def employeeCause(item: OutboxItem[EmployeeService.Notification]): PlanningRecalculationCause =
    item.data match
      case EmployeeService.Notification.EmployeeChanged(_) =>
        outboxCause("employees", item, PlanningTrigger.WorkforceCapacityChanged)

  /** A closure change alters everybody's capacity on its days, exactly like an employee change does for one employee. */
  private[service] def calendarCause(item: OutboxItem[CompanyCalendarService.Notification]): PlanningRecalculationCause =
    item.data match
      case CompanyCalendarService.Notification.CompanyCalendarChanged =>
        outboxCause("company-calendar", item, PlanningTrigger.WorkforceCapacityChanged)

  /** The cause of the recalculation reacting to `item`, under a command id stable for the item: a retried batch is recalculated once. */
  private def outboxCause[N](namespace: String, item: OutboxItem[N], trigger: PlanningTrigger): PlanningRecalculationCause =
    val stableId = s"$namespace-${item.streamId}-${item.seqNr}"
    val requestId = UUID.nameUUIDFromBytes(stableId.getBytes(StandardCharsets.UTF_8)).nn
    PlanningRecalculationCause(trigger, Some(s"planning-recalc-$stableId"), Some(requestId))
end PlanningDependencyConsumer
