package io.gitbub.nicolasfara.rstmanager.api

import scala.concurrent.{ ExecutionContext, Future }

import io.github.nicolasfara.rstmanager.api.list.{ ListQuery, Page }

/** Reads that need every row of a collection (selectors, the planning board), over an API that answers one page at a time. */
object PagedReads:

  /**
   * Every row `page` gives, asking for the largest pages one after the other, in the order of the server. The first failure ends the read: a partial
   * list would look complete.
   */
  def all[A](page: ListQuery => Future[ApiClient.Result[Page[A]]])(using ExecutionContext): Future[ApiClient.Result[List[A]]] =
    def from(offset: Int, read: List[A]): Future[ApiClient.Result[List[A]]] =
      page(ListQuery(offset, ListQuery.maxLimit, "", None)).flatMap {
        case Left(error) => Future.successful(Left(error))
        // The list shrank meanwhile: past its end the server answers the last page, already read.
        case Right(found) if found.offset < offset => Future.successful(Right(read))
        case Right(found) =>
          val rows = read ++ found.items
          val next = found.offset + found.limit
          if next >= found.total then Future.successful(Right(rows)) else from(next, rows)
      }
    from(0, Nil)
end PagedReads
