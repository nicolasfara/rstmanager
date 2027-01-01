package io.github.nicolasfara.rstmanager.api.list

import io.circe.{ Decoder, Encoder }
import io.circe.generic.semiauto.{ deriveDecoder, deriveEncoder }

/**
 * One page of a list: its `items`, the `total` number of rows that match the query, the 0-based `offset` of the first item, the page size `limit`.
 */
final case class Page[A](items: List[A], total: Int, offset: Int, limit: Int) derives CanEqual:
  def map[B](f: A => B): Page[B] = Page(items.map(f), total, offset, limit)

object Page:

  /**
   * The page of `rows` of `limit` rows (at least 1) that holds the row at `offset`. An offset past the end gives the last page, so a list that shrank
   * never leaves the user on an empty page.
   */
  def of[A](rows: List[A], offset: Int, limit: Int): Page[A] =
    val size = limit.max(1)
    val total = rows.size
    val lastStart = (total - 1).max(0) / size * size
    val start = (offset.max(0) / size * size).min(lastStart)
    Page(rows.slice(start, start + size), total, start, size)

  given [A: Encoder]: Encoder[Page[A]] = deriveEncoder
  given [A: Decoder]: Decoder[Page[A]] = deriveDecoder
end Page
