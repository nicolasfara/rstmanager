package io.github.nicolasfara.rstmanager.planning.service

import java.time.LocalDate
import java.util.UUID

import io.github.nicolasfara.rstmanager.hr.domain.*
import io.github.nicolasfara.rstmanager.hr.domain.calendar.CompanyCalendar
import io.github.nicolasfara.rstmanager.planning.OrderFeasibilityService
import io.github.nicolasfara.rstmanager.planning.service.PlanningApiDtos.OrderFeasibilityResponse
import io.github.nicolasfara.rstmanager.time.JodaInterop.*
import io.github.nicolasfara.rstmanager.warehouse.domain.BusinessCalendar
import io.github.nicolasfara.rstmanager.work.domain.order.Order.InProgressOrder
import io.github.nicolasfara.rstmanager.work.service.OrderDtos.{ ManufacturingDto, MaterialCatalog, OrderRequest, ScheduledTaskDto }

import com.github.nscala_time.time.Imports.DateTime
import io.github.iltotore.iron.*
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

/**
 * The order check as the "Nuovo ordine" page drives it: a request built like the client does (calendar days at midnight UTC, empty manufacturing
 * dates filled with the work deadline), planned in the business zone, and the request rebuilt after "Usa data proposta".
 */
class OrderFeasibilityCheckTest extends AnyFlatSpecLike:
  private val monday: LocalDate = LocalDate.of(2026, 6, 15)
  private val now: DateTime = monday.toJoda.toDateTimeAtStartOfDay(BusinessCalendar.zone).nn

  private val workforce: List[Employee] = List(
    Employee(
      EmployeeId(UUID.fromString("00000000-0000-0000-0000-0000000000a1").nn),
      EmployeeInfo("Mario".refineUnsafe[Name], "Rossi".refineUnsafe[Surname]),
      Contract.FullTime(monday.minusYears(1).nn),
      BudgetHours(WeeklyHours.applyUnsafe(40), Nil),
    ),
  )

  // `Formats.toIso` of the client: a `yyyy-MM-dd` date input at midnight UTC.
  private def iso(day: String): String = s"${day}T00:00:00.000Z"

  private def manufacturing(code: String, completionDate: String, hours: Int, n: Int): ManufacturingDto =
    ManufacturingDto(
      code,
      completionDate,
      "not_started",
      List(ScheduledTaskDto(UUID.fromString(f"00000000-0000-0000-0000-$n%012d").nn, UUID.randomUUID().nn, "pending", hours * 60, Some(0), None)),
      Nil,
      None,
      None,
      None,
      None,
    )

  private def request(deadline: String, manufacturings: List[ManufacturingDto]): OrderRequest =
    OrderRequest(UUID.randomUUID().nn, iso("2026-06-01"), iso("2026-06-30"), deadline, "normal", manufacturings)

  private def check(body: OrderRequest): OrderFeasibilityResponse =
    body
      .toDomain(OrderFeasibilityService.candidateId.value, OrderFeasibilityService.candidateNumber, () => UUID.randomUUID().nn, MaterialCatalog.empty)
      .fold(
        errors => fail(errors.toChain.toList.mkString(", ")),
        (data, deadline) =>
          val result = OrderFeasibilityService.check(now, Nil, workforce, CompanyCalendar.empty, InProgressOrder(data, deadline))
          OrderFeasibilityResponse.fromDomain(deadline, result),
      )

  "The order check" should "suggest a deadline that the request rebuilt by the client confirms exactly" in:
    // 24 hours due Monday: one manufacturing inherits the deadline, the other is due on the same day explicitly.
    val deadline = iso("2026-06-15")
    val first = check(request(deadline, List(manufacturing("INHERITED", deadline, 8, 1), manufacturing("EXPLICIT", deadline, 16, 2))))

    first.late shouldBe true
    first.suggestedDeadline shouldEqual Some(iso("2026-06-17"))

    // "Usa data proposta": the deadline is the suggested day and both manufacturings follow it (`OrderDrafts.followSuggestedDeadline`).
    val suggested = first.suggestedDeadline.getOrElse(fail("no suggestion"))
    val rebuilt = check(request(suggested, List(manufacturing("INHERITED", suggested, 8, 1), manufacturing("EXPLICIT", suggested, 16, 2))))

    rebuilt.deadline shouldEqual suggested
    rebuilt.hasDelay shouldBe false

  it should "keep flagging an explicit date left on the old deadline day" in:
    val deadline = iso("2026-06-15")
    val suggested = iso("2026-06-17")
    val kept = check(request(suggested, List(manufacturing("INHERITED", suggested, 8, 1), manufacturing("EXPLICIT", deadline, 16, 2))))

    kept.lateManufacturings.map(_.code) shouldEqual List("EXPLICIT")
    kept.hasDelay shouldBe true
end OrderFeasibilityCheckTest
