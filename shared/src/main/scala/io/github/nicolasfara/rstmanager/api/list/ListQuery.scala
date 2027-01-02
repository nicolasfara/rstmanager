package io.github.nicolasfara.rstmanager.api.list

import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Column, Direction, SortBy }

/**
 * What a client asks of a paged list: the rows matching `search` (see [[SearchTerms]]), sorted by `sort` (the order of the server when `None`), cut
 * to the page of `limit` rows at `offset`. The SPA writes it in the URL ([[toParams]]), the server answers it with [[run]].
 */
final case class ListQuery(offset: Int, limit: Int, search: String, sort: Option[SortBy]) derives CanEqual:

  /** The query parameters of the request. */
  def toParams: List[(String, Option[String])] =
    List(
      ListQuery.offsetParam -> Some(offset.toString),
      ListQuery.limitParam -> Some(limit.toString),
      ListQuery.searchParam -> Some(search),
      ListQuery.sortParam -> sort.map(_.column),
      ListQuery.descendingParam -> sort.map(by => (by.direction == Direction.Descending).toString),
    )

  /** The page of `rows` this query asks for; `fields` are the texts a row is searched in, `columns` the sortable columns. */
  def run[A](rows: List[A], fields: A => List[String], columns: Map[String, Column[A]]): Page[A] =
    val matches = SearchTerms.matcher(search)
    Page.of(Sorting.sort(rows.filter(row => matches(fields(row))), sort, columns), offset, limit)
end ListQuery

object ListQuery:
  val offsetParam: String = "offset"
  val limitParam: String = "limit"
  val searchParam: String = "q"
  val sortParam: String = "sort"
  val descendingParam: String = "desc"

  /** The page size of a request that does not give one. */
  val defaultLimit: Int = 25

  /** The largest page a client can ask for. The pages shown are smaller: this one serves the reads that follow every page (the selectors). */
  val maxLimit: Int = 500
end ListQuery
