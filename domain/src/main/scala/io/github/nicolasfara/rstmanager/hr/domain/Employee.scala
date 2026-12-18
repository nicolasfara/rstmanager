package io.github.nicolasfara.rstmanager.hr.domain

import io.github.nicolasfara.rstmanager.hr.domain.calendar.CompanyCalendar

import cats.data.{ Validated, ValidatedNec }
import cats.syntax.all.*
import com.github.nscala_time.time.Imports.LocalDate
import io.github.iltotore.iron.*
import monocle.syntax.all.*

/**
 * Employee master-data record (the state held by [[EmployeeAggregate]]): personal information, contract, and available budget hours.
 *
 * @param id
 *   Stable employee identifier.
 * @param info
 *   Employee name and surname.
 * @param contract
 *   Contract describing the employment relationship.
 * @param budgetHours
 *   Weekly hours budget with optional overrides.
 */
final case class Employee(id: EmployeeId, info: EmployeeInfo, contract: Contract, budgetHours: BudgetHours):
  /** Checks whether the employee is employed on a given calendar day (contract start and end dates included). */
  def isActiveAt(day: LocalDate): Boolean = contract.covers(day)

  /**
   * Working hours the employee is available for on `day`: none on a day that is not a working day of the company `calendar` (weekend or closure,
   * which wins over a working-day override) or outside the contract, otherwise the budgeted hours of the day ([[BudgetHours.getWorkingHoursForDay]]).
   *
   * This is the single availability rule; planning derives every employee's daily capacity from it.
   */
  def hoursOn(day: LocalDate, calendar: CompanyCalendar): DailyHours =
    if !calendar.isWorkingDay(day) || !isActiveAt(day) then DailyHours(0) else budgetHours.getWorkingHoursForDay(day)

  /** Returns a copy with an updated first name. */
  def updateName(name: String :| Name): Employee = this.focus(_.info.name).replace(name)

  /** Rules every employee must satisfy however it was built; the aggregate enforces them on every create and update. */
  def checkInvariants: ValidatedNec[EmployeeError, Employee] =
    Validated.condNec(!budgetHours.hasConflictingOverrides, this, EmployeeError.ConflictingHoursOverrides)
end Employee

object Employee:
  /**
   * Creates an `Employee` from a raw identifier and validated value objects.
   *
   * @param id
   *   Employee identifier.
   * @param name
   *   Raw first name.
   * @param surname
   *   Raw surname.
   * @param contract
   *   Employment contract.
   * @param defaultWeeklyHours
   *   Weekly hours budget before overrides.
   * @param overrides
   *   Initial hours overrides.
   */
  def createEmployee(
      id: EmployeeId,
      name: String,
      surname: String,
      contract: Contract,
      defaultWeeklyHours: Int,
      overrides: List[HoursOverride],
  ): ValidatedNec[String, Employee] =
    (
      Validated.validNec(id),
      EmployeeInfo.createEmployeeInfo(name, surname),
      Validated.validNec(contract),
      BudgetHours.createBudgetHours(defaultWeeklyHours, overrides),
    ).mapN(Employee.apply)
end Employee
