package io.github.nicolasfara.rstmanager.api.list

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.TaskResponse
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Column, Direction, SortBy }

/** The paged list of the catalog tasks: its sortable columns and its search fields. */
object TaskList:

  /** The keys of the sortable columns. */
  object Columns:
    val name: String = "name"
    val description: String = "description"
    val duration: String = "duration"
    val employee: String = "employee"

    val all: Set[String] = Set(name, description, duration, employee)

  private val byName: Option[SortBy] = Some(SortBy(Columns.name, Direction.Ascending))

  private def employeeName(names: Map[UUID, String], task: TaskResponse): Option[String] = task.defaultEmployeeId.flatMap(names.get)

  /** The sortable columns; `employees` resolves the default employee of a task to its name. */
  def columns(employees: Map[UUID, String]): Map[String, Column[TaskResponse]] =
    Map(
      Columns.name -> Column.text(_.name),
      Columns.description -> Column.optionalText(_.description),
      Columns.duration -> Column.by(_.requiredMinutes),
      Columns.employee -> Column.optionalText(employeeName(employees, _)),
    )

  /** The page of `tasks` that `query` asks for. Unsorted, and among the ties of a sort, they go by name (then by id: names may repeat). */
  def page(tasks: List[TaskResponse], query: ListQuery, employees: Map[UUID, String]): Page[TaskResponse] =
    query.run(
      Sorting.sort(tasks.sortBy(_.id.toString), byName, columns(employees)),
      task => ListSearch.task(task, employeeName(employees, task)),
      columns(employees),
    )
end TaskList
