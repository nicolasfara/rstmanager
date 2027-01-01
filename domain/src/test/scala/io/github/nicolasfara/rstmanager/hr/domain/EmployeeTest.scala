package io.github.nicolasfara.rstmanager.hr.domain

import java.time.LocalDate

import io.github.nicolasfara.rstmanager.TestIds
import io.github.nicolasfara.rstmanager.hr.domain.calendar.{ ClosureId, CompanyCalendar, CompanyClosure }

import cats.data.ValidatedNec
import io.github.iltotore.iron.*
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class EmployeeTest extends AnyFlatSpecLike:
  private val ids: TestIds = TestIds()

  /** Fixed reference day: the domain never reads the clock, so the tests must not either. */
  private val today: LocalDate = LocalDate.parse("2026-06-15")

  private def validOrFail[A](value: ValidatedNec[String, A]): A =
    value.fold(errors => fail(errors.toChain.toList.mkString(", ")), identity)

  private def createEmployee(
      name: String,
      surname: String,
      contract: Contract,
      weeklyHours: Int,
      overrides: List[HoursOverride],
  ): ValidatedNec[String, Employee] =
    Employee.createEmployee(EmployeeId(ids.next()), name, surname, contract, weeklyHours, overrides)

  "Contract.createFixedTerm" should "reject an end date before the start date" in:
    Contract.createFixedTerm(today, today.minusDays(1)).isValid shouldBe false

  it should "accept a one-day contract, since the end date is the last day of employment" in:
    Contract.createFixedTerm(today, today).isValid shouldBe true

  "Employee.createEmployee" should "accumulate nested validation errors" in:
    val contract = Contract.createFullTime(today.minusMonths(1))
    val result = Employee.createEmployee(EmployeeId(ids.next()), "", "Doe", contract, -1, Nil)

    result.isValid shouldBe false
    result.swap.foreach(_.length shouldEqual 2L)

  "An Employee" should "be inactive when the contract is terminated" in:
    val contract = validOrFail(
      Contract.createFixedTerm(
        today.minusMonths(2),
        today.minusDays(1),
      ),
    )
    val employee = validOrFail(createEmployee("John", "Doe", contract, 40, Nil))

    employee.isActiveAt(today) shouldBe false

  it should "be active when the contract is ongoing" in:
    val contract = validOrFail(
      Contract.createFixedTerm(
        today.minusMonths(1),
        today.plusMonths(1),
      ),
    )
    val employee = validOrFail(createEmployee("Jane", "Smith", contract, 40, Nil))

    employee.isActiveAt(today) shouldBe true

  it should "be inactive before the contract start date" in:
    val contract = Contract.createFullTime(today.plusDays(1).nn)
    val employee = validOrFail(createEmployee("Future", "Starter", contract, 40, Nil))

    employee.isActiveAt(today) shouldBe false

  it should "be active through the last day of a fixed-term contract and inactive the day after" in:
    val start = today
    val end = start.plusDays(2).nn
    val contract = validOrFail(Contract.createFixedTerm(start, end))
    val employee = validOrFail(createEmployee("Fixed", "Term", contract, 40, Nil))

    employee.isActiveAt(start) shouldBe true
    employee.isActiveAt(start.plusDays(1)) shouldBe true
    employee.isActiveAt(end) shouldBe true
    employee.isActiveAt(end.plusDays(1)) shouldBe false

  it should "reject overlapping vacations, and a working day inside a vacation, through its invariants" in:
    val contract = Contract.createFullTime(today.minusMonths(1))
    val vacation = validOrFail(VacationOverride.createVacationOverride(today, today.plusDays(3)))
    val overlapping = validOrFail(VacationOverride.createVacationOverride(today.plusDays(2), today.plusDays(5)))
    val insideVacation = validOrFail(WorkingDayOverride.createWorkingDayOverride(6, Some("Straordinario"), today.plusDays(1)))
    val afterVacation = validOrFail(WorkingDayOverride.createWorkingDayOverride(6, Some("Straordinario"), today.plusDays(4)))

    validOrFail(createEmployee("Eve", "Foster", contract, 40, List(vacation, overlapping))).checkInvariants.isValid shouldBe false
    validOrFail(createEmployee("Frank", "Green", contract, 40, List(vacation, insideVacation))).checkInvariants.isValid shouldBe false
    validOrFail(createEmployee("Gina", "Hale", contract, 40, List(vacation, afterVacation))).checkInvariants.isValid shouldBe true

  it should "drop the surrounding blanks of the name and surname, rejecting blank ones" in:
    val contract = Contract.createFullTime(today.minusMonths(1))
    val employee = validOrFail(createEmployee("  Ugo ", "\tTesta  ", contract, 40, Nil))
    (employee.info.name: String, employee.info.surname: String) shouldEqual (("Ugo", "Testa"))
    createEmployee(" ", "   ", contract, 40, Nil).swap.map(_.length).toOption shouldEqual Some(2L)

  "WorkingDayOverride.createWorkingDayOverride" should "drop a blank reason and the surrounding blanks of a present one" in:
    validOrFail(WorkingDayOverride.createWorkingDayOverride(4, Some("   "), today)).reason shouldBe None
    validOrFail(WorkingDayOverride.createWorkingDayOverride(4, Some(" Recupero "), today)).reason.map(reason => reason: String) shouldEqual Some(
      "Recupero",
    )

  "Employee" should "update the nested name through optics" in:
    val contract = Contract.createFullTime(today.minusMonths(1))
    val employee = validOrFail(createEmployee("Grace", "Hill", contract, 40, Nil))

    val updated = employee.updateName("Georgia".refineUnsafe[Name])

    updated.info.name.toString shouldEqual "Georgia"
    updated.info.surname shouldEqual employee.info.surname
    updated.contract shouldEqual employee.contract
    updated.budgetHours shouldEqual employee.budgetHours

  "Employee.hoursOn" should "give the budgeted hours of a working day of an active employee" in:
    // 2026-06-15 is a Monday.
    val employee = validOrFail(createEmployee("Ivo", "Lodi", Contract.createFullTime(today.minusMonths(1)), 40, Nil))

    employee.hoursOn(today, CompanyCalendar.empty).value shouldEqual 8
    employee.hoursOn(today.plusDays(5), CompanyCalendar.empty).value shouldEqual 0
    employee.hoursOn(today.minusMonths(2), CompanyCalendar.empty).value shouldEqual 0

  it should "give no hours on a company closure, even with a working-day override for that day" in:
    val workingDay = validOrFail(WorkingDayOverride.createWorkingDayOverride(6, Some("Straordinario"), today))
    val employee = validOrFail(createEmployee("Lia", "Monti", Contract.createFullTime(today.minusMonths(1)), 40, List(workingDay)))
    val closure = validOrFail(CompanyClosure.createPeriod(ClosureId(ids.next()), today, today.plusDays(1), "Inventario"))
    val calendar = CompanyCalendar(List(closure))

    employee.hoursOn(today, CompanyCalendar.empty).value shouldEqual 6
    employee.hoursOn(today, calendar).value shouldEqual 0
    employee.hoursOn(today.plusDays(1), calendar).value shouldEqual 0
    employee.hoursOn(today.plusDays(2), calendar).value shouldEqual 8
end EmployeeTest
