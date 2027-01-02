package io.github.nicolasfara.rstmanager.api.list

import io.github.nicolasfara.rstmanager.api.Dtos.EmployeeResponse
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Column, Direction, SortBy }

/** The paged list of the employees: its sortable columns and its search fields. */
object EmployeeList:

  /** The keys of the sortable columns. */
  object Columns:
    val employee: String = "employee"

    val all: Set[String] = Set(employee)

  private val byName: Option[SortBy] = Some(SortBy(Columns.employee, Direction.Ascending))

  /** An employee as the lists show it: "Nome Cognome". */
  def employeeName(e: EmployeeResponse): String = s"${e.name} ${e.surname}"

  /** The sortable columns. */
  val columns: Map[String, Column[EmployeeResponse]] = Map(Columns.employee -> Column.text(employeeName))

  /** The page of `employees` that `query` asks for. Unsorted, and among the ties of a sort, they go by name (then by id: names may repeat). */
  def page(employees: List[EmployeeResponse], query: ListQuery): Page[EmployeeResponse] =
    query.run(Sorting.sort(employees.sortBy(_.id.toString), byName, columns), ListSearch.employee, columns)
end EmployeeList
