package io.github.nicolasfara.rstmanager.work.domain.manufacturing

import java.time.Instant
import java.util.UUID

import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.warehouse.domain.Quantity
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingAggregate.*
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingError.*
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingService.Command
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.events.ManufacturingEvent.*
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }

import cats.Id
import edomata.core.{ CommandMessage, EdomatonResult, RequestContext }
import edomata.syntax.all.*
import io.github.iltotore.iron.*
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class ManufacturingTest extends AnyFlatSpecLike:
  private val manufacturingId: ManufacturingId = ManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000501").nn)
  private val cutting = TaskId(UUID.fromString("00000000-0000-0000-0000-000000000301").nn)
  private val assembly = TaskId(UUID.fromString("00000000-0000-0000-0000-000000000302").nn)
  private val finishing = TaskId(UUID.fromString("00000000-0000-0000-0000-000000000303").nn)

  private val dependencies = ManufacturingDependencies().addTaskDependencies(assembly, Set(cutting))

  private val profile = MaterialId(UUID.fromString("00000000-0000-0000-0000-000000000c01").nn)
  private val glass = MaterialId(UUID.fromString("00000000-0000-0000-0000-000000000c02").nn)

  private def validManufacturing(): Manufacturing =
    Manufacturing
      .createManufacturing(
        manufacturingId,
        "MFG-TEST",
        "Serramento standard",
        Some("Ciclo standard"),
        List(cutting, assembly),
        dependencies,
        Map.empty,
        Map.empty,
        Nil,
      )
      .toEither
      .toOption
      .get

  private def run(
      command: Command,
      state: ManufacturingAggregate,
  ): EdomatonResult[
    ManufacturingAggregate,
    io.github.nicolasfara.rstmanager.work.domain.manufacturing.events.ManufacturingEvent,
    ManufacturingError,
    ManufacturingService.Notification,
  ] =
    val message = CommandMessage("message-1", Instant.parse("2026-06-14T12:00:00Z").nn, manufacturingId.toString, command)
    ManufacturingService[Id].execute(RequestContext(message, state))

  "Manufacturing.createManufacturing" should "accept a valid non-empty task composition with dependencies" in:
    val result =
      Manufacturing
        .createManufacturing(
          manufacturingId,
          "MFG-TEST",
          "Serramento standard",
          None,
          List(cutting, assembly),
          dependencies,
          Map.empty,
          Map.empty,
          Nil,
        )

    result.isValid shouldEqual true
    result.foreach { manufacturing =>
      manufacturing.id shouldEqual manufacturingId
      manufacturing.taskIds.toList shouldEqual List(cutting, assembly)
      manufacturing.dependencies.toEdgePairs shouldEqual List(assembly -> cutting)
    }

  it should "drop the surrounding blanks of code, name and description, rejecting a blank code or name and dropping a blank description" in:
    val trimmed = Manufacturing
      .createManufacturing(
        manufacturingId,
        " MFG-TEST ",
        "  Serramento ",
        Some(" Su misura "),
        List(cutting),
        ManufacturingDependencies(),
        Map.empty,
        Map.empty,
        Nil,
      )
      .toOption
    trimmed.map(manufacturing =>
      (manufacturing.code: String, manufacturing.name: String, manufacturing.description.map(text => text: String)),
    ) shouldEqual
      Some(("MFG-TEST", "Serramento", Some("Su misura")))
    Manufacturing
      .createManufacturing(
        manufacturingId,
        "MFG-TEST",
        "Serramento",
        Some("   "),
        List(cutting),
        ManufacturingDependencies(),
        Map.empty,
        Map.empty,
        Nil,
      )
      .toOption
      .map(_.description) shouldEqual Some(None)
    Manufacturing
      .createManufacturing(manufacturingId, "  ", " ", None, List(cutting), ManufacturingDependencies(), Map.empty, Map.empty, Nil)
      .swap
      .map(_.length)
      .toOption shouldEqual Some(2L)

  it should "reject an empty task composition" in:
    Manufacturing
      .createManufacturing(manufacturingId, "MFG-TEST", "Serramento standard", None, Nil, ManufacturingDependencies(), Map.empty, Map.empty, Nil)
      .isValid shouldEqual false

  it should "reject duplicate task ids" in:
    Manufacturing
      .createManufacturing(
        manufacturingId,
        "MFG-TEST",
        "Serramento standard",
        None,
        List(cutting, cutting),
        ManufacturingDependencies(),
        Map.empty,
        Map.empty,
        Nil,
      )
      .isValid shouldEqual false

  it should "reject dependencies that reference tasks outside the composition" in:
    val outsideDependency = ManufacturingDependencies().addTaskDependencies(assembly, Set(finishing))

    Manufacturing
      .createManufacturing(
        manufacturingId,
        "MFG-TEST",
        "Serramento standard",
        None,
        List(cutting, assembly),
        outsideDependency,
        Map.empty,
        Map.empty,
        Nil,
      )
      .isValid shouldEqual false

  it should "accept default employees referencing tasks of the composition" in:
    val employee = EmployeeId(UUID.fromString("00000000-0000-0000-0000-000000000101").nn)
    val result = Manufacturing.createManufacturing(
      manufacturingId,
      "MFG-TEST",
      "Serramento standard",
      None,
      List(cutting, assembly),
      dependencies,
      Map(cutting -> employee),
      Map.empty,
      Nil,
    )

    result.isValid shouldEqual true
    result.foreach(_.defaultEmployees shouldEqual Map(cutting -> employee))

  it should "reject default employees referencing tasks outside the composition" in:
    val employee = EmployeeId(UUID.fromString("00000000-0000-0000-0000-000000000101").nn)

    Manufacturing
      .createManufacturing(
        manufacturingId,
        "MFG-TEST",
        "Serramento standard",
        None,
        List(cutting, assembly),
        dependencies,
        Map(finishing -> employee),
        Map.empty,
        Nil,
      )
      .isValid shouldEqual false

  it should "accept task hours overrides referencing tasks of the composition and refine them" in:
    val result = Manufacturing.createManufacturing(
      manufacturingId,
      "MFG-TEST",
      "Serramento standard",
      None,
      List(cutting, assembly),
      dependencies,
      Map.empty,
      Map(cutting -> 12),
      Nil,
    )

    result.isValid shouldEqual true
    result.foreach { manufacturing =>
      manufacturing.taskDurations.get(cutting).map(_.value) shouldEqual Some(12)
      manufacturing.durationForTask(cutting, TaskDuration(4)).value shouldEqual 12
      manufacturing.durationForTask(assembly, TaskDuration(4)).value shouldEqual 4
    }

  it should "reject task hours overrides referencing tasks outside the composition" in:
    Manufacturing
      .createManufacturing(
        manufacturingId,
        "MFG-TEST",
        "Serramento standard",
        None,
        List(cutting, assembly),
        dependencies,
        Map.empty,
        Map(finishing -> 8),
        Nil,
      )
      .isValid shouldEqual false

  it should "reject negative task hours overrides" in:
    Manufacturing
      .createManufacturing(
        manufacturingId,
        "MFG-TEST",
        "Serramento standard",
        None,
        List(cutting, assembly),
        dependencies,
        Map.empty,
        Map(cutting -> -1),
        Nil,
      )
      .isValid shouldEqual false

  it should "reject cyclic dependencies" in:
    val cycle = ManufacturingDependencies()
      .addTaskDependencies(cutting, Set(assembly))
      .addTaskDependencies(assembly, Set(cutting))

    Manufacturing
      .createManufacturing(manufacturingId, "MFG-TEST", "Serramento standard", None, List(cutting, assembly), cycle, Map.empty, Map.empty, Nil)
      .isValid shouldEqual false

  private def withMaterials(materials: List[ManufacturingMaterial]) =
    Manufacturing.createManufacturing(
      manufacturingId,
      "MFG-TEST",
      "Serramento standard",
      None,
      List(cutting, assembly),
      dependencies,
      Map.empty,
      Map.empty,
      materials,
    )

  it should "accept distinct materials with positive quantities per unit" in:
    val materials = List(ManufacturingMaterial(profile, Quantity(2500L)), ManufacturingMaterial(glass, Quantity(1000L)))
    withMaterials(materials).toOption.map(_.materials) shouldEqual Some(materials)

  it should "reject a material listed twice and a zero quantity, reporting both" in:
    val result = withMaterials(
      List(
        ManufacturingMaterial(profile, Quantity(1000L)),
        ManufacturingMaterial(profile, Quantity(2000L)),
        ManufacturingMaterial(glass, Quantity.zero),
      ),
    )
    result.fold(_.toChain.toList, _ => Nil) shouldEqual List(
      s"Ogni materiale deve comparire in una sola riga (con la quantità totale per unità): ${profile.value}",
      s"Le quantità dei materiali devono essere maggiori di zero: ${glass.value}",
    )

  "ManufacturingService" should "create a catalog manufacturing through the event-sourced service" in:
    val manufacturing = validManufacturing()
    val result = run(Command.Create(manufacturing), Empty)

    result match
      case EdomatonResult.Accepted(newState, events, notifications) =>
        newState shouldEqual Active(manufacturing)
        events.toChain.toList shouldEqual List(ManufacturingCreated(manufacturing))
        notifications.toList shouldEqual List(ManufacturingService.Notification.ManufacturingChanged(manufacturingId))
      case other => fail(s"Unexpected result: $other")

  it should "update an active catalog manufacturing" in:
    val manufacturing = validManufacturing()
    val updated = manufacturing.copy(name = "Serramento premium".refineUnsafe[ManufacturingName])
    val result = run(Command.Update(updated), Active(manufacturing))

    result match
      case EdomatonResult.Accepted(newState, events, notifications) =>
        newState shouldEqual Active(updated)
        events.toChain.toList shouldEqual List(ManufacturingUpdated(updated))
        notifications.toList shouldEqual List(ManufacturingService.Notification.ManufacturingChanged(manufacturingId))
      case other => fail(s"Unexpected result: $other")

  it should "delete an active catalog manufacturing" in:
    val manufacturing = validManufacturing()
    val result = run(Command.Delete, Active(manufacturing))

    result match
      case EdomatonResult.Accepted(newState, events, notifications) =>
        newState shouldEqual Deleted(manufacturing)
        events.toChain.toList shouldEqual List(ManufacturingDeleted)
        notifications.toList shouldEqual List(ManufacturingService.Notification.ManufacturingChanged(manufacturing.id))
      case other => fail(s"Unexpected result: $other")

  it should "reject updates when the manufacturing does not exist" in:
    val result = run(Command.Update(validManufacturing()), Empty)

    result match
      case EdomatonResult.Rejected(notifications, reasons) =>
        reasons.toChain.toList shouldEqual List(ManufacturingNotFound)
        notifications shouldBe empty
      case other => fail(s"Unexpected result: $other")
end ManufacturingTest
