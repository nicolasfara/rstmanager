package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.*

import io.gitbub.nicolasfara.rstmanager.Equality.given
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import PlanningBoard.*

/** Unit tests for the pure derivations of the planning board. */
final class PlanningBoardSpec extends AnyFunSuite with Matchers:

  private def id(n: Int): UUID = UUID.fromString(f"00000000-0000-0000-0000-$n%012d").nn

  private def slice(task: Int, day: String): ScheduledTaskSliceDto =
    ScheduledTaskSliceDto(id(1), id(10), id(task), day, CandidateEmployeeDto(id(50), 8, 60), 0)

  private def state(result: Option[PlanningResultDto], inProgress: Option[InProgressPlanningDto]): PlanningStateDto =
    PlanningStateDto("completed", 1L, None, result, inProgress, Nil, None, None)

  private def task(n: Int, status: String, completion: Option[String]): ScheduledTaskDto =
    ScheduledTaskDto(id(n), id(100 + n), status, 60, Some(60), completion)

  private def order(n: Int, status: String, tasks: List[ScheduledTaskDto]): OrderResponse =
    val manufacturing = ManufacturingResponse(id(n * 10), s"M-$n", "2026-12-20", "in_progress", None, None, None, tasks, Nil, None)
    OrderResponse(id(n), s"ORD-$n", id(900), status, "normal", "2026-12-01", "2026-12-20", None, List(manufacturing), None, Nil)

  test("the urgency follows the days left to the manufacturing deadline"):
    urgencyFor(Some(-1)).label shouldBe "In ritardo"
    urgencyFor(Some(0)).label shouldBe "Scade oggi"
    urgencyFor(Some(1)).label shouldBe "Scade domani"
    urgencyFor(Some(3)).label shouldBe "Tra 3 giorni"
    urgencyFor(Some(4)).label shouldBe "In tempo"
    urgencyFor(None).label shouldBe ""

  test("a completed attempt lists its schedules by day, sorted"):
    val result = PlanningResultDto(
      List(DailyScheduleDto("2026-12-11", List(slice(2, "2026-12-11"))), DailyScheduleDto("2026-12-10", List(slice(1, "2026-12-10")))),
      Nil,
      Nil,
      Nil,
      Nil,
    )
    val days = slicesByDay(state(Some(result), None))
    days.map(_._1) shouldBe List("2026-12-10", "2026-12-11")
    days.map(_._2.map(_.taskId)) shouldBe List(List(id(1)), List(id(2)))

  test("an attempt in progress groups its slices by day; no attempt has no days"):
    val inProgress = InProgressPlanningDto(List(slice(1, "2026-12-11"), slice(2, "2026-12-10"), slice(3, "2026-12-11")), Nil, Nil, Nil, Nil)
    val days = slicesByDay(state(None, Some(inProgress)))
    days.map(_._1) shouldBe List("2026-12-10", "2026-12-11")
    days.map(_._2.map(_.taskId)) shouldBe List(List(id(2)), List(id(1), id(3)))
    slicesByDay(state(None, None)) shouldBe Nil

  test("the diagnostics come from the result, else from the attempt in progress"):
    val warning = PlanningWarningDto("Capacità ridotta")
    val inProgress = InProgressPlanningDto(Nil, Nil, Nil, Nil, List(warning))
    diagnostics(state(None, Some(inProgress)))._4.map(_.message) shouldBe List("Capacità ridotta")
    diagnostics(state(Some(PlanningResultDto(Nil, Nil, Nil, Nil, Nil)), Some(inProgress)))._4 shouldBe Nil
    diagnostics(state(None, None))._1 shouldBe Nil

  test("the occurrence numbers the identical slices of a day"):
    val a = slice(1, "2026-12-10")
    val b = slice(2, "2026-12-10")
    withOccurrence(List(a, b, a)).map((s, n) => s"${s.taskId.toString.takeRight(1)}:$n") shouldBe List("1:0", "2:0", "1:1")

  test("the days of one week share its key, a day a week later does not"):
    weeksOf(List("2026-12-09", "2026-12-10")).size shouldBe 1
    weeksOf(List("2026-12-09", "2026-12-16", "2026-12-10")).size shouldBe 2

  test("the completed tasks skip the cancelled orders and come most recently completed first"):
    val orders = List(
      order(1, "in_progress", List(task(1, "completed", Some("2026-12-02")), task(2, "pending", None), task(3, "completed", Some("2026-12-05")))),
      order(2, "cancelled", List(task(4, "completed", Some("2026-12-09")))),
    )
    completedRows(orders).map(_.task.id) shouldBe List(id(3), id(1))

  test("a delay is phrased by the days it slips"):
    delayAmount("2026-12-10T12:00:00", "2026-12-11T12:00:00") shouldBe "Slitta di 1 giorno"
    delayAmount("2026-12-10T12:00:00", "2026-12-13T12:00:00") shouldBe "Slitta di 3 giorni"
    delayAmount("2026-12-10T12:00:00", "2026-12-10T18:00:00") shouldBe "Data invariata"
    delayAmount("2026-12-10T12:00:00", "2026-12-08T12:00:00") shouldBe "Anticipa di 2 giorni"
    delayAmount("non è una data", "2026-12-08T12:00:00") shouldBe "Date da verificare"
end PlanningBoardSpec
