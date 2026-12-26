package io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled

import java.util.UUID

import io.github.nicolasfara.rstmanager.hr.domain.EmployeeId
import io.github.nicolasfara.rstmanager.warehouse.domain.{ Amount, Quantity, UnitPrice }
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.{ ManufacturingCode, ManufacturingDependencies }
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.ScheduledManufacturing.*
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.ScheduledManufacturingError.*
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTask, ScheduledTaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTask.*

import cats.data.NonEmptyList
import cats.syntax.all.*
import com.github.nscala_time.time.Imports.DateTime
import io.github.iltotore.iron.*
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

class ScheduledManufacturingTest extends AnyFlatSpecLike, ScalaCheckPropertyChecks:
  private val at: DateTime = DateTime.parse("2026-06-15T10:00:00Z")

  // ---------------------------------------------------------------------------
  // Generators
  // ---------------------------------------------------------------------------

  private val genUUID: Gen[UUID] = Gen.delay(UUID.randomUUID().nn)
  private val genScheduledTaskId: Gen[ScheduledTaskId] = genUUID.map(ScheduledTaskId(_))
  private val genTaskId: Gen[TaskId] = genUUID.map(TaskId(_))
  private val genScheduledManufacturingId: Gen[ScheduledManufacturingId] = genUUID.map(ScheduledManufacturingId(_))
  private val genEmployeeId: Gen[EmployeeId] = genUUID.map(EmployeeId(_))
  private val genHours: Gen[TaskDuration] = Gen.posNum[Int].map(TaskDuration.applyUnsafe)

  private val genPendingTask: Gen[PendingTask] =
    for
      id <- genScheduledTaskId
      taskId <- genTaskId
      hours <- genHours
    yield PendingTask(id, taskId, hours)

  private val genInProgressTask: Gen[InProgressTask] =
    for
      id <- genScheduledTaskId
      taskId <- genTaskId
      expectedDuration <- genHours
      completedDuration <- genHours
    yield InProgressTask(id, taskId, expectedDuration, completedDuration)

  private val genScheduledTask: Gen[ScheduledTask] =
    Gen.oneOf(genPendingTask, genInProgressTask)

  private val genMaterialLine: Gen[ScheduledMaterial] =
    for
      materialId <- genUUID.map(MaterialId(_))
      quantity <- Gen.choose(1L, 1000000000L).map(Quantity.applyUnsafe)
      unitPrice <- Gen.choose(0L, 100000000L).map(UnitPrice.applyUnsafe)
    yield ScheduledMaterial(materialId, quantity, unitPrice)

  private val fixedCode: String :| ManufacturingCode = "MFG-TEST".refineUnsafe[ManufacturingCode]

  private def genInfo(tasks: NonEmptyList[ScheduledTask]): Gen[ScheduledManufacturingInfo] =
    genScheduledManufacturingId.map(ScheduledManufacturingInfo(_, fixedCode, DateTime.now(), tasks, ManufacturingDependencies()))

  private val genNonEmptyTaskList: Gen[NonEmptyList[ScheduledTask]] =
    Gen.nonEmptyListOf(genScheduledTask).map(NonEmptyList.fromListUnsafe)

  private val genNotStarted: Gen[NotStartedManufacturing] =
    genNonEmptyTaskList.flatMap(tasks => genInfo(tasks).map(NotStartedManufacturing.apply))

  // Flat triple (mfg, taskId, hours) for advance/rollback forAll lambdas.
  private val genNotStartedWithInProgressAndHours: Gen[(NotStartedManufacturing, ScheduledTaskId, TaskDuration)] =
    for
      focus <- genInProgressTask
      rest <- Gen.listOf(genScheduledTask)
      info <- genInfo(NonEmptyList(focus, rest))
      hours <- genHours
    yield (NotStartedManufacturing(info), focus.id, hours)

  // Flat triple for single-task complete/revert forAll lambdas.
  private val genNotStartedSingleAndHours: Gen[(NotStartedManufacturing, ScheduledTaskId, TaskDuration)] =
    for
      task <- genInProgressTask
      info <- genInfo(NonEmptyList.one(task))
      hours <- genHours
    yield (NotStartedManufacturing(info), task.id, hours)

  // ---------------------------------------------------------------------------
  // Hours aggregation invariants
  // ---------------------------------------------------------------------------

  "ScheduledManufacturing" should "report expectedDuration equal to the sum of all tasks' expectedDuration" in:
    forAll(genNotStarted): mfg =>
      val expected = mfg.info.tasks.foldMap(_.expectedDuration)
      mfg.expectedDuration shouldEqual expected

  it should "report remainingDuration equal to the sum of all tasks' remainingDuration" in:
    forAll(genNotStarted): mfg =>
      val expected = mfg.info.tasks.foldMap(_.remainingDuration)
      mfg.remainingDuration shouldEqual expected

  it should "report completedDuration equal to the sum of all tasks' completedDuration" in:
    forAll(genNotStarted): mfg =>
      val expected = mfg.info.tasks.foldMap(_.completedDuration)
      mfg.completedDuration shouldEqual expected

  // ---------------------------------------------------------------------------
  // addTask
  // ---------------------------------------------------------------------------

  "addTask" should "increase the task count by exactly 1" in:
    forAll(genNotStarted, genPendingTask): (mfg, task) =>
      val before = mfg.info.tasks.size
      mfg.addTask(task, Set.empty, None).info.tasks.size shouldEqual before + 1

  it should "make the new task findable by its ID afterwards" in:
    forAll(genNotStarted, genPendingTask): (mfg, task) =>
      mfg.addTask(task, Set.empty, None).info.tasks.exists(_.id == task.id) shouldEqual true

  it should "preserve the IDs of all pre-existing tasks" in:
    forAll(genNotStarted, genPendingTask): (mfg, task) =>
      val originalIds = mfg.info.tasks.map(_.id).toList.toSet
      val updatedIds = mfg.addTask(task, Set.empty, None).info.tasks.map(_.id).toList.toSet
      originalIds.subsetOf(updatedIds) shouldEqual true

  // ---------------------------------------------------------------------------
  // removeTask
  // ---------------------------------------------------------------------------

  "removeTask" should "return TaskIdNotFound for an ID that does not exist" in:
    forAll(genNotStarted, genScheduledTaskId): (mfg, unknownId) =>
      whenever(!mfg.info.tasks.exists(_.id == unknownId)):
        mfg.removeTask(unknownId) shouldEqual Left(TaskIdNotFound(unknownId))

  it should "return ManufacturingWithNoTasks when the manufacturing has a single task" in:
    forAll(genPendingTask.flatMap(t => genInfo(NonEmptyList.one(t)).map(NotStartedManufacturing.apply))): mfg =>
      val onlyId = mfg.info.tasks.head.id
      mfg.removeTask(onlyId) shouldEqual Left(ManufacturingWithNoTasks)

  it should "decrease task count by 1 on success" in:
    // At least two tasks are needed to allow removal
    forAll(genNotStarted.suchThat(_.info.tasks.size >= 2)): mfg =>
      val targetId = mfg.info.tasks.head.id
      val result = mfg.removeTask(targetId)
      result.isRight shouldEqual true
      result.foreach(_.info.tasks.size shouldEqual mfg.info.tasks.size - 1)

  it should "make the removed task's ID absent from the updated task list" in:
    forAll(genNotStarted.suchThat(_.info.tasks.size >= 2)): mfg =>
      val targetId = mfg.info.tasks.head.id
      mfg
        .removeTask(targetId)
        .foreach: updated =>
          updated.info.tasks.exists(_.id == targetId) shouldEqual false

  it should "be consistent with addTask: add then remove yields the original task count" in:
    forAll(genNotStarted, genPendingTask): (mfg, newTask) =>
      val roundtrip = mfg.addTask(newTask, Set.empty, None).removeTask(newTask.id)
      roundtrip.isRight shouldEqual true
      roundtrip.foreach(_.info.tasks.size shouldEqual mfg.info.tasks.size)

  it should "record the preferred employee of the new task when provided" in:
    forAll(genNotStarted, genPendingTask, genEmployeeId): (mfg, task, employeeId) =>
      mfg.addTask(task, Set.empty, Some(employeeId)).info.taskPreferredEmployees.get(task.id) shouldEqual Some(employeeId)

  it should "not record any preferred employee when none is provided" in:
    forAll(genNotStarted, genPendingTask): (mfg, task) =>
      mfg.addTask(task, Set.empty, None).info.taskPreferredEmployees.contains(task.id) shouldEqual false

  "removeTask" should "drop the removed task's preferred employee" in:
    forAll(genNotStarted, genPendingTask, genEmployeeId): (mfg, task, employeeId) =>
      val removed = mfg.addTask(task, Set.empty, Some(employeeId)).removeTask(task.id)
      removed.isRight shouldEqual true
      removed.foreach(_.info.taskPreferredEmployees.contains(task.id) shouldEqual false)

  // ---------------------------------------------------------------------------
  // withTaskPreferredEmployee
  // ---------------------------------------------------------------------------

  "withTaskPreferredEmployee" should "set and then clear the preference of an existing task" in:
    forAll(genNotStarted, genEmployeeId): (mfg, employeeId) =>
      val targetId = mfg.info.tasks.head.id
      val set = mfg.withTaskPreferredEmployee(targetId, Some(employeeId))
      set.isRight shouldEqual true
      set.foreach { updated =>
        updated.info.taskPreferredEmployees.get(targetId) shouldEqual Some(employeeId)
        updated
          .withTaskPreferredEmployee(targetId, None)
          .foreach(_.info.taskPreferredEmployees.contains(targetId) shouldEqual false)
      }

  it should "return TaskIdNotFound for an unknown task" in:
    forAll(genNotStarted, genScheduledTaskId, genEmployeeId): (mfg, unknownId, employeeId) =>
      whenever(!mfg.info.tasks.exists(_.id == unknownId)):
        mfg.withTaskPreferredEmployee(unknownId, Some(employeeId)) shouldEqual Left(TaskIdNotFound(unknownId))

  // ---------------------------------------------------------------------------
  // advanceTask / rollbackTask
  // ---------------------------------------------------------------------------

  "advanceTask" should "return TaskIdNotFound for an unknown ID" in:
    forAll(genNotStarted, genScheduledTaskId, genHours): (mfg, unknownId, hours) =>
      whenever(!mfg.info.tasks.exists(_.id == unknownId)):
        mfg.advanceTask(unknownId, hours, at) shouldEqual Left(TaskIdNotFound(unknownId))

  it should "increase the total completedDuration by the advanced amount" in:
    forAll(genNotStartedWithInProgressAndHours): t =>
      val (mfg, taskId, hours) = t
      val result = mfg.advanceTask(taskId, hours, at)
      result.isRight shouldEqual true
      result.foreach: updated =>
        updated.completedDuration.value shouldEqual mfg.completedDuration.value + hours.value

  it should "transition a NotStartedManufacturing to InProgressManufacturing" in:
    forAll(genNotStartedWithInProgressAndHours): t =>
      val (mfg, taskId, hours) = t
      mfg.advanceTask(taskId, hours, at).foreach(_ shouldBe a[InProgressManufacturing])

  "rollbackTask" should "return TaskIdNotFound for an unknown ID" in:
    forAll(genNotStarted, genScheduledTaskId, genHours): (mfg, unknownId, hours) =>
      whenever(!mfg.info.tasks.exists(_.id == unknownId)):
        mfg.rollbackTask(unknownId, hours, at) shouldEqual Left(TaskIdNotFound(unknownId))

  "advanceTask then rollbackTask" should "be a roundtrip: total completedDuration is unchanged" in:
    forAll(genNotStartedWithInProgressAndHours): t =>
      val (mfg, taskId, hours) = t
      val roundtrip = mfg.advanceTask(taskId, hours, at).flatMap(_.rollbackTask(taskId, hours, at))
      roundtrip.isRight shouldEqual true
      roundtrip.foreach(_.completedDuration shouldEqual mfg.completedDuration)

  // ---------------------------------------------------------------------------
  // completeTask
  // ---------------------------------------------------------------------------

  "completeTask" should "return TaskIdNotFound for an unknown ID" in:
    forAll(genNotStarted, genScheduledTaskId, genHours): (mfg, unknownId, hours) =>
      whenever(!mfg.info.tasks.exists(_.id == unknownId)):
        mfg.completeTask(unknownId, hours, at) shouldEqual Left(TaskIdNotFound(unknownId))

  it should "transition to CompletedManufacturing when the last task is completed" in:
    forAll(genNotStartedSingleAndHours): t =>
      val (mfg, taskId, hours) = t
      mfg.completeTask(taskId, hours, at).foreach(_ shouldBe a[CompletedManufacturing])

  it should "stay in InProgressManufacturing when there are still incomplete tasks" in:
    val genTwoInProgressAndHours: Gen[(NotStartedManufacturing, ScheduledTaskId, TaskDuration)] =
      for
        t1 <- genInProgressTask
        t2 <- genInProgressTask
        rest <- Gen.listOf(genScheduledTask)
        info <- genInfo(NonEmptyList(t1, t2 :: rest))
        hours <- genHours
      yield (NotStartedManufacturing(info), t1.id, hours)
    forAll(genTwoInProgressAndHours): t =>
      val (mfg, taskId, hours) = t
      mfg.completeTask(taskId, hours, at).foreach(_ shouldBe a[InProgressManufacturing])

  // ---------------------------------------------------------------------------
  // revertTaskToInProgress
  // ---------------------------------------------------------------------------

  "revertTaskToInProgress" should "return TaskIdNotFound for an unknown ID" in:
    forAll(genNotStarted, genScheduledTaskId): (mfg, unknownId) =>
      whenever(!mfg.info.tasks.exists(_.id == unknownId)):
        mfg.revertTaskToInProgress(unknownId, at) shouldEqual Left(TaskIdNotFound(unknownId))

  it should "transition a CompletedManufacturing back to InProgressManufacturing" in:
    forAll(genNotStartedSingleAndHours): t =>
      val (mfg, taskId, hours) = t
      val result =
        for
          completed <- mfg.completeTask(taskId, hours, at)
          reverted <- completed.revertTaskToInProgress(completed.info.tasks.head.id, at)
        yield reverted
      result.isRight shouldEqual true
      result.foreach(_ shouldBe a[InProgressManufacturing])

  "A completed manufacturing" should "keep its completion instant when a completed task's estimate or progress is corrected later" in:
    val started = at.minusDays(10).nn
    val completedOn = at.minusDays(5).nn
    val later = at.plusDays(30).nn
    val first = CompletedTask(ScheduledTaskId(UUID.randomUUID().nn), TaskId(UUID.randomUUID().nn), TaskDuration(60), TaskDuration(60), completedOn)
    val second = CompletedTask(ScheduledTaskId(UUID.randomUUID().nn), TaskId(UUID.randomUUID().nn), TaskDuration(30), TaskDuration(40), completedOn)
    val info = ScheduledManufacturingInfo(
      ScheduledManufacturingId(UUID.randomUUID().nn),
      fixedCode,
      at,
      NonEmptyList.of(first, second),
      ManufacturingDependencies(),
    )
    val completed = CompletedManufacturing(info, started, completedOn)
    val corrections = List(
      completed.changeTaskExpectedDuration(second.id, TaskDuration(35), later),
      completed.setTaskProgress(first.id, TaskDuration(70), later),
      completed.removeTask(second.id),
    )
    corrections.foreach {
      case Right(CompletedManufacturing(_, startedAt, completedAt)) =>
        startedAt shouldEqual started
        completedAt shouldEqual completedOn
      case other => fail(s"Expected a completed manufacturing, got $other")
    }

  it should "reopen when a correction leaves a task open, and when an open task is added" in:
    val completedOn = at.minusDays(5).nn
    val done = CompletedTask(ScheduledTaskId(UUID.randomUUID().nn), TaskId(UUID.randomUUID().nn), TaskDuration(60), TaskDuration(60), completedOn)
    val info =
      ScheduledManufacturingInfo(ScheduledManufacturingId(UUID.randomUUID().nn), fixedCode, at, NonEmptyList.one(done), ManufacturingDependencies())
    val completed = CompletedManufacturing(info, at.minusDays(10).nn, completedOn)
    completed.changeTaskExpectedDuration(done.id, TaskDuration(90), at).map(_.status) shouldEqual Right(ManufacturingStatus.InProgress)
    val pending = PendingTask(ScheduledTaskId(UUID.randomUUID().nn), TaskId(UUID.randomUUID().nn), TaskDuration(15))
    completed.addTask(pending, Set.empty, None).status shouldEqual ManufacturingStatus.InProgress

  "withMaterials" should "keep a completed manufacturing completed, with its timestamps" in:
    forAll(genNotStartedSingleAndHours, Gen.listOf(genMaterialLine)): (t, materials) =>
      val (mfg, taskId, hours) = t
      mfg.completeTask(taskId, hours, at) match
        case Right(completed: CompletedManufacturing) =>
          completed.withMaterials(materials) shouldEqual completed.copy(info = completed.info.copy(materials = materials))
        case other => fail(s"Expected a completed manufacturing, got $other")

  it should "replace only the materials, whatever the lifecycle state" in:
    forAll(genNotStarted, Gen.listOf(genMaterialLine)): (mfg, materials) =>
      val paused = PausedManufacturing(mfg.info, Some("attesa"), at, at.plusHours(1).nn)
      List(mfg, InProgressManufacturing(mfg.info, at), paused).foreach { state =>
        val updated = state.withMaterials(materials)
        updated.status shouldEqual state.status
        updated.info shouldEqual state.info.copy(materials = materials)
      }

  "materialsCost" should "sum the line costs, each rounded to the cent" in:
    val info = ScheduledManufacturingInfo(
      ScheduledManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000701").nn),
      fixedCode,
      at,
      NonEmptyList.one(
        PendingTask(ScheduledTaskId(UUID.fromString("00000000-0000-0000-0000-000000000801").nn), TaskId(UUID.randomUUID().nn), TaskDuration(60)),
      ),
      ManufacturingDependencies(),
      materials = List(
        // 2.5 m at 18.50 €/m = 46.25 €
        ScheduledMaterial(MaterialId(UUID.randomUUID().nn), Quantity(2500L), UnitPrice(185000L)),
        // 0.333 kg at 0.1000 €/kg = 0.0333 € → 0.03 €
        ScheduledMaterial(MaterialId(UUID.randomUUID().nn), Quantity(333L), UnitPrice(1000L)),
      ),
    )

    info.materials.map(_.lineCost) shouldEqual List(Amount(4625L), Amount(3L))
    info.materialsCost shouldEqual Amount(4628L)
    info.copy(materials = Nil).materialsCost shouldEqual Amount.zero

  "The manufacturing quantity (×N)" should "default to 1 and accept only 1 to 999" in:
    val info = ScheduledManufacturingInfo(
      ScheduledManufacturingId(UUID.fromString("00000000-0000-0000-0000-000000000601").nn),
      "MFG-1".refineUnsafe[ManufacturingCode],
      at,
      NonEmptyList.one(
        PendingTask(
          ScheduledTaskId(UUID.fromString("00000000-0000-0000-0000-000000000401").nn),
          TaskId(UUID.fromString("00000000-0000-0000-0000-000000000301").nn),
          TaskDuration(60),
        ),
      ),
      ManufacturingDependencies(),
    )
    (info.quantity: Int) shouldEqual 1
    List(0, 1, 999, 1000, -3).map(_.refineEither[ManufacturingQuantity].isRight) shouldEqual List(false, true, true, false, false)
    forAll(Gen.chooseNum(1, 999)) { n =>
      n.refineEither[ManufacturingQuantity].map(quantity => info.copy(quantity = quantity).quantity: Int) shouldEqual Right(n)
    }
end ScheduledManufacturingTest
