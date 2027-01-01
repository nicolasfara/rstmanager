package io.github.nicolasfara.rstmanager.service.codecs

import java.time.ZonedDateTime
import java.util.UUID

import io.github.nicolasfara.rstmanager.TestIds
import io.github.nicolasfara.rstmanager.customer.domain.CustomerId
import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.service.codecs.WorkCodecs.given
import io.github.nicolasfara.rstmanager.warehouse.domain.{ Quantity, UnitPrice }
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.{
  Manufacturing,
  ManufacturingCode,
  ManufacturingDependencies,
  ManufacturingId,
  ManufacturingMaterial,
}
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.{
  ScheduledManufacturing,
  ScheduledManufacturingId,
  ScheduledManufacturingInfo,
  ScheduledMaterial,
}
import io.github.nicolasfara.rstmanager.work.domain.order.*
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTask, ScheduledTaskId }

import cats.data.NonEmptyList
import io.circe.syntax.*
import io.github.iltotore.iron.*
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class WorkCodecsTest extends AnyFlatSpecLike:
  private val ids: TestIds = TestIds()

  private val day: ZonedDateTime = ZonedDateTime.parse("2026-06-15T00:00:00Z")
  private val firstManufacturingId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000701").nn)
  private val secondManufacturingId: ScheduledManufacturingId = ScheduledManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000702").nn)

  private def manufacturing(id: ScheduledManufacturingId): ScheduledManufacturing =
    ScheduledManufacturing.NotStartedManufacturing(
      ScheduledManufacturingInfo(
        id,
        "MFG-TEST".refineUnsafe[ManufacturingCode],
        day,
        NonEmptyList.one(
          ScheduledTask.PendingTask(ScheduledTaskId(ids.next()), TaskId(ids.next()), TaskDuration(8)),
        ),
        ManufacturingDependencies(),
      ),
    )

  private def orderData(): OrderData =
    OrderData(
      OrderId(UUID.fromString("00000000-0000-0000-0000-000000000703").nn),
      "ORD-703".refineUnsafe[OrderNumber],
      CustomerId(UUID.fromString("00000000-0000-0000-0000-000000000704").nn),
      day,
      day.plusDays(5).nn,
      OrderPriority.Normal,
      NonEmptyList.of(manufacturing(firstManufacturingId), manufacturing(secondManufacturingId)),
      Some("with dependencies"),
      OrderDependencies.empty.addManufacturingDependencies(secondManufacturingId, Set(firstManufacturingId)),
    )

  "OrderData codec" should "round-trip the manufacturing dependency graph" in:
    val data = orderData()
    val decoded = data.asJson.as[OrderData].fold(err => fail(s"Decoding failed: $err"), identity)

    decoded.dependencies.toEdgePairs shouldEqual List((secondManufacturingId, firstManufacturingId))
    decoded.id shouldEqual data.id

  it should "decode order data persisted before the dependency graph existed" in:
    val legacyJson = orderData().asJson.mapObject(_.remove("dependencies"))
    val decoded = legacyJson.as[OrderData].fold(err => fail(s"Decoding failed: $err"), identity)

    decoded.dependencies.toEdgePairs shouldBe empty
    decoded.setOfManufacturing.map(_.info.id).toList shouldEqual List(firstManufacturingId, secondManufacturingId)

  "ScheduledManufacturingInfo codec" should "round-trip per-task preferred employees" in:
    val taskInstanceId: ScheduledTaskId = ScheduledTaskId(UUID.fromString("00000000-0000-0000-0000-000000000705").nn)
    val employeeId = EmployeeId(UUID.fromString("00000000-0000-0000-0000-000000000101").nn)
    val info = manufacturing(firstManufacturingId).info.copy(taskPreferredEmployees = Map(taskInstanceId -> employeeId))
    val decoded = info.asJson.as[ScheduledManufacturingInfo].fold(err => fail(s"Decoding failed: $err"), identity)

    decoded.taskPreferredEmployees shouldEqual Map(taskInstanceId -> employeeId)

  it should "decode info persisted before per-task preferred employees existed" in:
    val legacyJson = manufacturing(firstManufacturingId).info.asJson.mapObject(_.remove("taskPreferredEmployees"))
    val decoded = legacyJson.as[ScheduledManufacturingInfo].fold(err => fail(s"Decoding failed: $err"), identity)

    decoded.taskPreferredEmployees shouldBe empty
    decoded.id shouldEqual firstManufacturingId

  it should "round-trip materials with their exact quantities and frozen prices" in:
    val materials = List(
      ScheduledMaterial(MaterialId(UUID.fromString("00000000-0000-0000-0000-000000000901").nn), Quantity(2500L), UnitPrice(185000L)),
      ScheduledMaterial(MaterialId(UUID.fromString("00000000-0000-0000-0000-000000000902").nn), Quantity(1L), UnitPrice(1L)),
    )
    val info = manufacturing(firstManufacturingId).info.copy(materials = materials)
    val json = info.asJson

    json.hcursor.downField("materials").downArray.get[Long]("quantity") shouldEqual Right(2500L)
    json.as[ScheduledManufacturingInfo].map(_.materials) shouldEqual Right(materials)

  it should "require the materials, which the journal upcaster adds to older rows" in:
    manufacturing(firstManufacturingId).info.asJson.mapObject(_.remove("materials")).as[ScheduledManufacturingInfo].isLeft shouldBe true

  "Manufacturing codec" should "decode catalog templates persisted before default employees existed" in:
    val taskId: TaskId = TaskId(UUID.fromString("00000000-0000-0000-0000-000000000301").nn)
    val employeeId = EmployeeId(UUID.fromString("00000000-0000-0000-0000-000000000101").nn)
    val template = Manufacturing
      .createManufacturing(
        ManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000706").nn),
        "MFG-TEST",
        "Serramento standard",
        None,
        List(taskId),
        ManufacturingDependencies(),
        Map(taskId -> employeeId),
        Map(taskId -> 9),
        Nil,
      )
      .toEither
      .fold(errors => fail(s"Invalid template: $errors"), identity)

    val roundTripped = template.asJson.as[Manufacturing].fold(err => fail(s"Decoding failed: $err"), identity)
    roundTripped.defaultEmployees shouldEqual Map(taskId -> employeeId)
    roundTripped.taskDurations.get(taskId).map(_.value) shouldEqual Some(9)

    val legacyJson = template.asJson.mapObject(_.remove("defaultEmployees").remove("taskDurations"))
    val decoded = legacyJson.as[Manufacturing].fold(err => fail(s"Decoding failed: $err"), identity)
    decoded.defaultEmployees shouldBe empty
    decoded.taskDurations shouldBe empty
    decoded.taskIds.toList shouldEqual List(taskId)

  it should "round-trip the per-unit materials and decode templates persisted before they existed as having none" in:
    val taskId: TaskId = TaskId(UUID.fromString("00000000-0000-0000-0000-000000000301").nn)
    val materials = List(ManufacturingMaterial(MaterialId(UUID.fromString("00000000-0000-0000-0000-000000000901").nn), Quantity(2500L)))
    val template = Manufacturing
      .createManufacturing(
        ManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000707").nn),
        "MFG-TEST",
        "Serramento standard",
        None,
        List(taskId),
        ManufacturingDependencies(),
        Map.empty,
        Map.empty,
        materials,
      )
      .toEither
      .fold(errors => fail(s"Invalid template: $errors"), identity)

    template.asJson.hcursor.downField("materials").downArray.get[Long]("quantity") shouldEqual Right(2500L)
    template.asJson.as[Manufacturing].map(_.materials) shouldEqual Right(materials)
    template.asJson.mapObject(_.remove("materials")).as[Manufacturing].map(_.materials) shouldEqual Right(Nil)

  "ScheduledManufacturingInfo codec" should "round-trip the multiplier and decode info persisted before it existed as ×1" in:
    val info = manufacturing(firstManufacturingId).info.copy(quantity = 4)
    info.asJson.hcursor.get[Int]("quantity") shouldEqual Right(4)
    info.asJson.as[ScheduledManufacturingInfo].map(_.quantity: Int) shouldEqual Right(4)
    info.asJson.mapObject(_.remove("quantity")).as[ScheduledManufacturingInfo].map(_.quantity: Int) shouldEqual Right(1)

  it should "reject a multiplier out of 1 to 999" in:
    val json = manufacturing(firstManufacturingId).info.asJson
    List(0, 1000).map(n => json.mapObject(_.add("quantity", n.asJson)).as[ScheduledManufacturingInfo].isLeft) shouldEqual List(true, true)
end WorkCodecsTest
