package io.gitbub.nicolasfara.rstmanager.ui

import io.github.nicolasfara.rstmanager.api.list.ListQuery
import io.github.nicolasfara.rstmanager.api.list.Sorting.SortBy

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.ui.Components.btnSmall

/**
 * The pagination state of one list (see [[Paging]]) and its pager bar, for a list paged by the server ([[query]]) or on screen ([[view]]). Create it
 * next to the list's `loadable`, outside `renderResult`, so the page and the page size survive the in-place reloads.
 */
final class Pagination(initialSize: Int):
  val page: Var[Int] = Var(0)
  val size: Var[Int] = Var(initialSize)

  /** Back to the first page, e.g. when the filter of the list changes. */
  def reset(): Unit = page.set(0)

  /** What to ask the server for: the current page of the rows matching `search`, in the order of `sort`. */
  def query(search: Signal[String], sort: Signal[Option[SortBy]]): Signal[ListQuery] =
    page.signal.combineWith(size.signal, search, sort).map((shown, rows, text, by) => ListQuery(shown * rows, rows, text, by))

  /** The current page of `items`; a new slice equal to the shown one (e.g. a keystroke that keeps the same matches) is not emitted again. */
  def slice[A](items: Signal[List[A]]): Signal[Paging.PageSlice[A]] =
    items.combineWith(page.signal, size.signal).map(Paging.slice).distinct

  /** Renders the current page of `items` with `render`, followed by the pager bar. */
  def view[A](items: Signal[List[A]])(render: List[A] => HtmlElement): HtmlElement =
    val current = slice(items)
    div(child <-- current.map(shown => render(shown.items)), controls(current))

  /** Variant of [[view]] for a list already loaded. */
  def view[A](items: List[A])(render: List[A] => HtmlElement): HtmlElement = view(Signal.fromValue(items))(render)

  /**
   * The pager bar: shown rows, page size, previous/next. Hidden while the whole list fits in the smallest page, so short lists stay uncluttered. The
   * arrows move from the page actually shown, which may differ from `page` after clamping. The bar is built once and only its texts and states follow
   * the slice, so the arrow or the page-size select just used keeps the keyboard focus.
   */
  def controls(current: Signal[Paging.PageSlice[?]]): HtmlElement =
    // The wrapper hides the bar (`hidden` on the flex row itself would compete with `flex`).
    div(
      cls <-- current.map(shown => if shown.total <= Paging.pageSizes.min then "hidden" else ""),
      div(
        cls := "flex flex-wrap items-center justify-between gap-2 border-t border-slate-100 px-4 py-2 text-xs text-slate-500",
        span(child.text <-- current.map(shown => s"Mostrati ${shown.from}–${shown.to} di ${shown.total}")),
        div(
          cls := "flex items-center gap-2",
          label(
            cls := "flex items-center gap-1.5",
            "Righe per pagina",
            select(
              cls := "rounded-md border border-slate-300 px-1.5 py-0.5 text-xs text-slate-700 focus:border-slate-500 focus:outline-none",
              controlled(
                value <-- size.signal.map(_.toString),
                onChange.mapToValue --> { picked => picked.toIntOption.foreach { n => size.set(n); reset() } },
              ),
              Paging.pageSizes.map(n => option(value := n.toString, n.toString)),
            ),
          ),
          button(
            tpe := "button",
            cls := s"$btnSmall disabled:opacity-40",
            aria.label := "Pagina precedente",
            "‹",
            disabled <-- current.map(!_.hasPrevious),
            onClick.compose(_.sample(current)) --> (shown => page.set(shown.page - 1)),
          ),
          span(child.text <-- current.map(shown => s"Pagina ${shown.page + 1} di ${shown.pageCount}")),
          button(
            tpe := "button",
            cls := s"$btnSmall disabled:opacity-40",
            aria.label := "Pagina successiva",
            "›",
            disabled <-- current.map(!_.hasNext),
            onClick.compose(_.sample(current)) --> (shown => page.set(shown.page + 1)),
          ),
        ),
      ),
    )
  end controls
end Pagination
