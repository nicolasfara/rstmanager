package io.github.nicolasfara.rstmanager.planning.service

import java.time.OffsetDateTime
import java.util.UUID

import io.github.nicolasfara.rstmanager.hr.domain.{ EmployeeId, EmployeeService }
import io.github.nicolasfara.rstmanager.hr.domain.calendar.CompanyCalendarService
import io.github.nicolasfara.rstmanager.planning.PlanningTrigger
import io.github.nicolasfara.rstmanager.service.outbox.OutboxRelay
import io.github.nicolasfara.rstmanager.warehouse.domain.material.{ MaterialError, MaterialId, MaterialRecord, MaterialService }
import io.github.nicolasfara.rstmanager.warehouse.service.{ WarehouseConsumptionGateway, WarehouseConsumptionReconciler }
import io.github.nicolasfara.rstmanager.work.domain.order.{ Order, OrderId, OrderService }

import cats.data.{ NonEmptyChain, NonEmptyList }
import cats.effect.{ IO, Ref }
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import edomata.backend.{ OutboxItem, OutboxReader }
import edomata.core.MessageMetadata
import fs2.Stream
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class PlanningDependencyConsumerTest extends AnyFlatSpecLike:
  private val orderId: OrderId = OrderId(UUID.fromString("00000000-0000-0000-0000-000000000021").nn)
  private val otherOrderId: OrderId = OrderId(UUID.fromString("00000000-0000-0000-0000-000000000023").nn)
  private val employeeId: EmployeeId = EmployeeId(UUID.fromString("00000000-0000-0000-0000-000000000022").nn)
  private val time: OffsetDateTime = OffsetDateTime.parse("2026-06-15T10:15:30Z").nn

  "PlanningDependencyConsumer" should "derive a stable order recalculation cause from an outbox item" in:
    val item = OutboxItem(
      12L,
      orderId.toString,
      time,
      OrderService.Notification.SchedulingRecalculationRequested(orderId),
      MessageMetadata("order-command"),
    )

    val first = PlanningDependencyConsumer.orderCause(item)
    val second = PlanningDependencyConsumer.orderCause(item)

    first shouldEqual second
    first.trigger shouldEqual PlanningTrigger.OrderChanged(orderId)
    first.commandId shouldEqual Some(s"planning-recalc-orders-$orderId-12")
    first.requestId should not be empty

  it should "map employee changes to workforce recalculation" in:
    val item = OutboxItem(
      9L,
      employeeId.toString,
      time,
      EmployeeService.Notification.EmployeeChanged(employeeId),
      MessageMetadata("employee-command"),
    )

    val cause = PlanningDependencyConsumer.employeeCause(item)

    cause.trigger shouldEqual PlanningTrigger.WorkforceCapacityChanged
    cause.commandId shouldEqual Some(s"planning-recalc-employees-$employeeId-9")
    cause.requestId should not be empty

  it should "map company calendar changes to a stable workforce recalculation" in:
    val item = OutboxItem(
      3L,
      "company-calendar",
      time,
      CompanyCalendarService.Notification.CompanyCalendarChanged,
      MessageMetadata("calendar-command"),
    )

    val cause = PlanningDependencyConsumer.calendarCause(item)

    cause shouldEqual PlanningDependencyConsumer.calendarCause(item)
    cause.trigger shouldEqual PlanningTrigger.WorkforceCapacityChanged
    cause.commandId shouldEqual Some("planning-recalc-company-calendar-company-calendar-3")
    cause.requestId should not be empty

  private def orderItem(seqNr: Long, id: OrderId): OutboxItem[OrderService.Notification] =
    OutboxItem(seqNr, id.toString, time, OrderService.Notification.SchedulingRecalculationRequested(id), MessageMetadata("order-command"))

  /** An outbox holding `items` once, recording what the relay marks as sent. */
  private final class FakeOutbox(items: List[OutboxItem[OrderService.Notification]], sent: Ref[IO, List[Long]])
      extends OutboxReader[IO, OrderService.Notification]:
    override def read: Stream[IO, OutboxItem[OrderService.Notification]] = Stream.emits(items)
    override def markAllAsSent(marked: NonEmptyChain[OutboxItem[OrderService.Notification]]): IO[Unit] =
      sent.update(_ ++ marked.toChain.toList.map(_.seqNr))

  /** A recalculator recording the causes it receives, failing on every one when `failing`. */
  private final class RecordingRecalculator(seen: Ref[IO, List[PlanningRecalculationCause]], failing: Boolean) extends PlanningRecalculator:
    override def recalculate(trigger: PlanningTrigger): IO[PlanningRecalculationResult] =
      recalculate(PlanningRecalculationCause.manual(trigger))
    override def recalculate(cause: PlanningRecalculationCause): IO[PlanningRecalculationResult] =
      seen.update(_ :+ cause) >>
        (if failing then IO.raiseError(new RuntimeException("planning down")) else IO.pure(PlanningRecalculationResult.skipped))
    override def serialized[A](attempt: IO[A]): IO[A] = attempt

  /** A warehouse gateway without orders or materials, recording the orders the reconciliation loads. */
  private final class RecordingGateway(loaded: Ref[IO, List[OrderId]]) extends WarehouseConsumptionGateway:
    override def orderIds: IO[List[OrderId]] = IO.pure(Nil)
    override def loadOrder(id: OrderId): IO[Option[Order]] = loaded.update(_ :+ id).as(None)
    override def listMaterials: IO[List[MaterialRecord]] = IO.pure(Nil)
    override def setConsumption(
        materialId: MaterialId,
        command: MaterialService.Command.SetConsumption,
        commandId: String,
    ): IO[Either[MaterialError, Unit]] =
      IO.pure(Right(()))

  it should "react to a batch of order notifications with one recalculation, under the last item's cause, and one reconciliation of each order" in:
    val items = List(orderItem(1L, orderId), orderItem(2L, otherOrderId), orderItem(3L, orderId))
    List(false, true).foreach { planningFails =>
      val (causes, loaded, sent) =
        (Ref.of[IO, List[PlanningRecalculationCause]](Nil), Ref.of[IO, List[OrderId]](Nil), Ref.of[IO, List[Long]](Nil)).tupled.unsafeRunSync()
      val reconciler = WarehouseConsumptionReconciler.make(RecordingGateway(loaded), IO.realTimeInstant).unsafeRunSync()
      val reactions = PlanningDependencyConsumer.orderReactions(RecordingRecalculator(causes, planningFails), reconciler)
      OutboxRelay("orders", FakeOutbox(items, sent), Stream.empty, OutboxRelay.defaultBackoff)(reactions).compile.drain.unsafeRunSync()
      withClue(s"planning fails: $planningFails") {
        // A failing planning reaction stops neither the warehouse one nor the relay: the batch is still marked as sent.
        causes.get.unsafeRunSync() shouldEqual List(PlanningDependencyConsumer.orderCause(orderItem(3L, orderId)))
        loaded.get.unsafeRunSync() shouldEqual List(orderId, otherOrderId)
        sent.get.unsafeRunSync() shouldEqual List(1L, 2L, 3L)
      }
    }

  it should "name each order of a batch once, in the order of its first notification" in:
    val batch = NonEmptyList.of(orderItem(1L, otherOrderId), orderItem(2L, orderId), orderItem(3L, otherOrderId))

    PlanningDependencyConsumer.orderIds(batch) shouldEqual List(otherOrderId, orderId)

  it should "isolate a failing reaction" in:
    val batch = NonEmptyList.one(orderItem(7L, orderId))

    noException should be thrownBy
      PlanningDependencyConsumer.isolated("warehouse", batch)(IO.raiseError(new RuntimeException("warehouse down"))).unsafeRunSync()

  it should "recalculate once per batch of employee or calendar notifications, under the last item's cause" in:
    val employees = NonEmptyList
      .of(1L, 2L)
      .map(seqNr =>
        OutboxItem(seqNr, employeeId.toString, time, EmployeeService.Notification.EmployeeChanged(employeeId), MessageMetadata("employee-command")),
      )
    val calendar = NonEmptyList
      .of(4L, 5L)
      .map(seqNr =>
        OutboxItem(seqNr, "company-calendar", time, CompanyCalendarService.Notification.CompanyCalendarChanged, MessageMetadata("calendar-command")),
      )
    val causes = Ref.of[IO, List[PlanningRecalculationCause]](Nil).unsafeRunSync()
    val recalculator = RecordingRecalculator(causes, failing = false)

    (PlanningDependencyConsumer.employeeReactions(recalculator)(employees) >> PlanningDependencyConsumer.calendarReactions(recalculator)(calendar))
      .unsafeRunSync()

    causes.get.unsafeRunSync() shouldEqual List(
      PlanningDependencyConsumer.employeeCause(employees.last),
      PlanningDependencyConsumer.calendarCause(calendar.last),
    )
end PlanningDependencyConsumerTest
