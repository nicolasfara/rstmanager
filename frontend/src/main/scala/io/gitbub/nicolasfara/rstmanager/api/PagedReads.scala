package io.gitbub.nicolasfara.rstmanager.api

import scala.concurrent.{ ExecutionContext, Future }

import io.github.nicolasfara.rstmanager.api.Dtos.ApiError
import io.github.nicolasfara.rstmanager.api.list.{ ListQuery, Page }

/** Reads that need every row of a collection (selectors, the planning board), over an API that answers one page at a time. */
object PagedReads:

  /** How many times a list is read from the start before giving up, when it keeps changing between its pages. */
  val maxAttempts = 5

  /**
   * Every row `page` gives, asking for the largest pages one after the other, in the order of the server. The first failure ends the read: a partial
   * list would look complete.
   *
   * The pages are separate reads, so a row added or removed meanwhile shifts the next ones: rows would be skipped or repeated. When the `total`
   * changes, or the rows (told apart by `key`) are not as many as the total, the list is read again from the start, after `beforeRetry` (which must
   * drop cached pages). A removal and an addition that leave the total unchanged and repeat no row cannot be told.
   */
  def all[A, K](page: ListQuery => Future[ApiClient.Result[Page[A]]], beforeRetry: () => Unit)(key: A => K)(using
      ExecutionContext,
  ): Future[ApiClient.Result[List[A]]] =
    /** The rows from `offset` on, after the rows `read`; `None` when the list changed since the page that counted `total` rows. */
    def from(offset: Int, read: List[A], total: Option[Int]): Future[ApiClient.Result[Option[List[A]]]] =
      page(ListQuery(offset, ListQuery.maxLimit, "", None)).flatMap {
        case Left(error) => Future.successful(Left(error))
        case Right(found) if total.exists(_ != found.total) => Future.successful(Right(None))
        case Right(found) =>
          val rows = read ++ found.items
          val next = found.offset + found.limit
          if next < found.total then from(next, rows, Some(found.total))
          else Future.successful(Right(Option.when(rows.distinctBy(key).sizeIs == found.total)(rows)))
      }

    def attempt(left: Int): Future[ApiClient.Result[List[A]]] =
      from(0, Nil, None).flatMap {
        case Left(error) => Future.successful(Left(error))
        case Right(Some(rows)) => Future.successful(Right(rows))
        case Right(None) if left > 1 =>
          beforeRetry()
          attempt(left - 1)
        case Right(None) => Future.successful(Left(changing))
      }

    attempt(maxAttempts)
  end all

  private def changing: ApiError = ApiError("list-changing", "L'elenco sta cambiando mentre viene letto. Riprova tra poco.", Nil)
end PagedReads
