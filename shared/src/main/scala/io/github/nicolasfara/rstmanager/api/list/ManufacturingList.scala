package io.github.nicolasfara.rstmanager.api.list

import io.github.nicolasfara.rstmanager.api.Dtos.ManufacturingCatalogResponse
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Column, Direction, SortBy }

/** The paged list of the catalog manufacturings: its sortable columns and its search fields. */
object ManufacturingList:

  /** The keys of the sortable columns. */
  object Columns:
    val code: String = "code"
    val name: String = "name"
    val tasks: String = "tasks"
    val duration: String = "duration"

    val all: Set[String] = Set(code, name, tasks, duration)

  private val byCode: Option[SortBy] = Some(SortBy(Columns.code, Direction.Ascending))

  /** The sortable columns; the tasks sort by how many they are. */
  val columns: Map[String, Column[ManufacturingCatalogResponse]] =
    Map(
      Columns.code -> Column.text(_.code),
      Columns.name -> Column.text(_.name),
      Columns.tasks -> Column.by(_.tasks.size),
      Columns.duration -> Column.by(_.totalRequiredMinutes),
    )

  /** The page of `manufacturings` that `query` asks for. Unsorted, and among the ties of a sort, they go by code (then by id). */
  def page(manufacturings: List[ManufacturingCatalogResponse], query: ListQuery): Page[ManufacturingCatalogResponse] =
    query.run(Sorting.sort(manufacturings.sortBy(_.id.toString), byCode, columns), ListSearch.manufacturing, columns)
end ManufacturingList
