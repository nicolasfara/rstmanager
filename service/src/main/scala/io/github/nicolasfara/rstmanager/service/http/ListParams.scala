package io.github.nicolasfara.rstmanager.service.http

import io.github.nicolasfara.rstmanager.api.list.{ ListQuery, Page }
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Direction, SortBy }

import cats.data.{ NonEmptyChain, ValidatedNec }
import cats.syntax.all.*
import sttp.tapir.*

/** The raw query parameters of a paged list, checked by [[toQuery]] before use. */
final case class ListParams(offset: Option[Int], limit: Option[Int], search: Option[String], sort: Option[String], descending: Option[Boolean]):

  /** The query these parameters ask for, or every problem found; `columns` are the keys of the sortable columns of the list. */
  def toQuery(columns: Set[String]): ValidatedNec[String, ListQuery] =
    (
      offset.getOrElse(0).validNec[String].ensure(offsetError)(_ >= 0),
      limit.getOrElse(ListQuery.defaultLimit).validNec[String].ensure(limitError)(size => size >= 1 && size <= ListQuery.maxLimit),
      sort.traverse(column => column.validNec[String].ensure(sortError(column, columns))(columns.contains)),
    ).mapN { (from, size, column) =>
      val direction = if descending.contains(true) then Direction.Descending else Direction.Ascending
      ListQuery(from, size, search.getOrElse(""), column.map(SortBy(_, direction)))
    }

  private def offsetError = NonEmptyChain.one(s"${ListQuery.offsetParam}: deve essere maggiore o uguale a zero")

  private def limitError = NonEmptyChain.one(s"${ListQuery.limitParam}: deve essere compreso tra 1 e ${ListQuery.maxLimit}")

  private def sortError(column: String, columns: Set[String]) =
    NonEmptyChain.one(s"${ListQuery.sortParam}: colonna '$column' sconosciuta (ammesse: ${columns.toList.sorted.mkString(", ")})")
end ListParams

object ListParams:
  /** Named after the row type: a derived generic schema is named after the type parameter `A`, and OpenAPI merges the schemas that share a name. */
  given [A] => (row: Schema[A]) => Schema[Page[A]] =
    Schema.derived[Page[A]].name(row.name.map(name => Schema.SName("Page", List(name.fullName))))

  /** The query parameters every paged list takes; `columns` documents the sortable ones. */
  def input(columns: Set[String]): EndpointInput[ListParams] =
    query[Option[Int]](ListQuery.offsetParam)
      .description("Position of the first row, from 0 (default 0); past the end, the last page is returned.")
      .and(query[Option[Int]](ListQuery.limitParam).description(s"Rows per page, 1 to ${ListQuery.maxLimit} (default ${ListQuery.defaultLimit})."))
      .and(query[Option[String]](ListQuery.searchParam).description("Keep the rows in which every one of these blank-separated terms appears."))
      .and(
        query[Option[String]](ListQuery.sortParam)
          .description(s"Sort column: ${columns.toList.sorted.mkString(", ")} (default: the order of the list, for the orders the newest first)."),
      )
      .and(query[Option[Boolean]](ListQuery.descendingParam).description("Sort in descending order (default false)."))
      .mapTo[ListParams]
end ListParams
