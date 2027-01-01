package io.gitbub.nicolasfara.rstmanager.ui

import io.github.nicolasfara.rstmanager.api.list.{ ListQuery, Page }

/** A loaded `page` of a list, and whether a search or a filter was asked for: an empty page then does not mean that the list is empty. */
final case class ShownPage[A](page: Page[A], filtered: Boolean) derives CanEqual

object ShownPage:
  /** The `page` answered to `asked`. */
  def answering[A](asked: ListQuery)(page: Page[A]): ShownPage[A] = ShownPage(page, asked.search.trim.nn.nonEmpty)
