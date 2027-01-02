package io.gitbub.nicolasfara.rstmanager.ui

import io.github.nicolasfara.rstmanager.api.Dtos.{ CustomerResponse, EmployeeResponse }
import io.github.nicolasfara.rstmanager.api.list.{ CustomerList, EmployeeList }

/** How the pages name the records they reference, and the employee choices of their selects. */
object Names:

  /** A customer as the lists and forms show it: the business name when there is one, else "Nome Cognome". */
  def customer(c: CustomerResponse): String = CustomerList.customerName(c)

  /** An employee as the pages show it: "Nome Cognome". */
  def employee(e: EmployeeResponse): String = EmployeeList.employeeName(e)

  /** The `(value, label)` options of an employee select: a first "no employee" option (value "") labelled `noneLabel`, then `employees` by id. */
  def employeeOptions(employees: List[EmployeeResponse], noneLabel: String): List[(String, String)] =
    ("" -> noneLabel) :: employees.map(e => e.id.toString -> employee(e))
end Names
