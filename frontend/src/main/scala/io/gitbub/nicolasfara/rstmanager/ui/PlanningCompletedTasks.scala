package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.OrderResponse
import io.github.nicolasfara.rstmanager.api.list.Sorting.Column

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.auth.{ AuthService, Role }
import io.gitbub.nicolasfara.rstmanager.ui.Components.*
import io.gitbub.nicolasfara.rstmanager.ui.PlanningBoard.{ completedRows, CompletedRow }

/**
 * The "Task completati" section of the planning page: the completed tasks of the open orders, searched, sorted and paged, each with the "Riattiva"
 * button of an editable order (built by the page, `reactivateButton(row, extraCls)`, which opens its reactivation page).
 */
object PlanningCompletedTasks:

  /** The section over the loaded `orders`, naming the tasks with `catalogNames` (catalog task id -> name). */
  def apply(
      orders: Signal[List[OrderResponse]],
      catalogNames: Signal[Map[UUID, String]],
      reactivateButton: (CompletedRow, String) => HtmlElement,
  ): HtmlElement =
    // The layout on screen: the table from `sm` up, the cards below.
    val wide = mediaMatches("(min-width: 640px)")

    def completedRow(row: CompletedRow): HtmlElement =
      tr(
        cls := "border-b border-slate-100 last:border-0",
        td(
          cls := "px-4 py-2 font-medium text-slate-800",
          child.text <-- catalogNames.map(_.getOrElse(row.task.taskId, Formats.shortId(row.task.taskId))),
        ),
        td(cls := "px-4 py-2 text-slate-600", row.order.number),
        td(cls := "px-4 py-2 text-slate-500", row.manufacturing.code),
        td(
          cls := "px-4 py-2 tabular-nums text-slate-600",
          s"${Formats.duration(row.task.completedMinutes.getOrElse(0))}/${Formats.duration(row.task.expectedMinutes)}h",
        ),
        td(cls := "px-4 py-2 text-slate-500", row.task.completionDate.map(Formats.date).getOrElse("—")),
        td(
          cls := "px-4 py-2 text-right",
          if !AuthService.currentHasRole(Role.Operator) then emptyNode
          else if OrderStatus.isEditable(row.order.status) then reactivateButton(row, "")
          else span(cls := "text-xs text-slate-400", "ordine non modificabile"),
        ),
      )

    def completedCard(row: CompletedRow): HtmlElement =
      div(
        cls := "border-b border-slate-100 last:border-0 px-4 py-3 space-y-1.5",
        div(
          cls := "text-sm font-medium text-slate-800",
          child.text <-- catalogNames.map(_.getOrElse(row.task.taskId, Formats.shortId(row.task.taskId))),
        ),
        div(
          cls := "flex flex-wrap gap-x-4 gap-y-0.5 text-xs",
          span(span(cls := "text-slate-400", "Ordine "), span(cls := "text-slate-600", row.order.number)),
          span(span(cls := "text-slate-400", "Lavorazione "), span(cls := "text-slate-600", row.manufacturing.code)),
        ),
        div(
          cls := "flex flex-wrap gap-x-4 gap-y-0.5 text-xs",
          span(
            span(cls := "text-slate-400", "Ore "),
            span(
              cls := "tabular-nums text-slate-600",
              s"${Formats.duration(row.task.completedMinutes.getOrElse(0))}/${Formats.duration(row.task.expectedMinutes)}h",
            ),
          ),
          span(
            span(cls := "text-slate-400", "Completato "),
            span(cls := "text-slate-600", row.task.completionDate.map(Formats.date).getOrElse("—")),
          ),
        ),
        if !AuthService.currentHasRole(Role.Operator) then emptyNode
        else if OrderStatus.isEditable(row.order.status) then reactivateButton(row, "min-h-10") // the card only shows below `sm`: touch target
        else span(cls := "text-xs text-slate-400", "ordine non modificabile"),
      )

    val completedQuery = Var("")
    val completedPager = Pagination(Paging.defaultPageSize)
    val completedSearchFields: Signal[CompletedRow => List[String]] =
      catalogNames.map(names => row => row.order.number :: row.manufacturing.code :: names.get(row.task.taskId).toList)
    val completedSort = TableSort[CompletedRow](
      catalogNames.map { names =>
        Map(
          "task" -> Column.optionalText(row => names.get(row.task.taskId)),
          "order" -> Column.text(_.order.number),
          "manufacturing" -> Column.text(_.manufacturing.code),
          "hours" -> Column.by(_.task.completedMinutes.getOrElse(0)),
          "completed" -> Column.optionalText(_.task.completionDate),
        )
      },
      completedPager,
    )

    def completedSection(orders: List[OrderResponse]): HtmlElement =
      val all = completedRows(orders)
      card(
        div(
          cls := "flex flex-wrap items-center justify-between gap-3 border-b border-slate-100 px-4 py-3",
          div(
            div(cls := "text-sm font-semibold text-slate-800", s"Task completati (${all.size})"),
            div(cls := "text-xs text-slate-400", "Un task completato per errore può essere riattivato: torna tra i task pianificati."),
          ),
          Option.when(all.nonEmpty)(
            div(cls := "w-full sm:w-72", searchBox(completedQuery, "Cerca per task, ordine, lavorazione…", completedPager)),
          ),
          Option.when(all.nonEmpty)(
            div(
              cls := "w-full sm:hidden",
              completedSort.picker(
                List("task" -> "Task", "order" -> "Ordine", "manufacturing" -> "Lavorazione", "hours" -> "Ore", "completed" -> "Completato il"),
              ),
            ),
          ),
        ),
        if all.isEmpty then div(cls := "p-4", emptyState("Nessun task completato."))
        else
          searchedPages(
            completedSort.sorted(all),
            completedQuery.signal,
            completedSearchFields,
            completedPager,
            "Nessun task completato corrisponde alla ricerca.",
          ) { rows =>
            div(
              // Only the layout on screen is built: a card per row below `sm`, the table from `sm` up.
              child <-- wide.map { onWide =>
                if !onWide then div(cls := "sm:hidden", rows.map(completedCard))
                else
                  div(
                    cls := "hidden sm:block overflow-x-auto",
                    table(
                      cls := "w-full text-sm",
                      thead(
                        cls := "border-b border-slate-200 bg-slate-50 text-left text-xs uppercase tracking-wide text-slate-500",
                        tr(
                          completedSort.header("task", "Task", "px-4 py-2"),
                          completedSort.header("order", "Ordine", "px-4 py-2"),
                          completedSort.header("manufacturing", "Lavorazione", "px-4 py-2"),
                          completedSort.header("hours", "Ore", "px-4 py-2"),
                          completedSort.header("completed", "Completato il", "px-4 py-2"),
                          th(cls := "px-4 py-2"),
                        ),
                      ),
                      tbody(rows.map(completedRow)),
                    ),
                  )
              },
            )
          },
      )
    end completedSection

    div(child <-- orders.map(completedSection))
  end apply
end PlanningCompletedTasks
