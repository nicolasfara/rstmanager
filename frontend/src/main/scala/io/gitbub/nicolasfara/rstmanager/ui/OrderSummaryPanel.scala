package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.util.Try

import io.github.nicolasfara.rstmanager.api.Dtos.*

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.ui.Components.*

/**
 * The inline summary of an order in the orders list (expanded row of the table, toggle of a mobile card): per manufacturing its code and name, ×N,
 * status, deadline, preferred employee and hours progress, then its tasks with employee, progress and status. Built only from the order and the
 * catalogs the page already loaded (no request of its own).
 */
object OrderSummaryPanel:

  /** The names the panel shows in place of ids, from the catalogs loaded by the page. */
  final case class Lookups(tasks: Map[UUID, String], manufacturings: Map[String, String], employees: Map[UUID, String])

  object Lookups:
    val empty: Lookups = Lookups(Map.empty, Map.empty, Map.empty)

  // ---- Pure derivations --------------------------------------------------------------------------

  /** `(done, expected)` minutes of manufacturing `m`: the sums over its tasks. */
  def progressOf(m: ManufacturingResponse): (Int, Int) =
    (m.tasks.map(_.completedMinutes.getOrElse(0)).sum, m.tasks.map(_.expectedMinutes).sum)

  /** Whether the deadline of `m` (its day) is before `today` (`yyyy-MM-dd`) while `m` is not completed. */
  def isOverdue(m: ManufacturingResponse, today: String): Boolean =
    val day = DayText.dayOf(m.completionDate)
    m.status != "completed" && day.nonEmpty && day < today

  /** The name shown next to the code of `m`: its description, else the name of the catalog template with the same code. */
  def nameOf(m: ManufacturingResponse, catalogNames: Map[String, String]): Option[String] =
    m.description.map(_.trim.nn).filter(_.nonEmpty).orElse(catalogNames.get(m.code))

  /** Whether the materials cost (decimal text) is above zero. */
  def hasMaterialsCost(cost: String): Boolean = Try(BigDecimal(cost.trim.nn)).toOption.exists(_ > 0)

  /** How many tasks of a manufacturing the panel lists before "Mostra altri N task". */
  val visibleTaskLimit: Int = 4

  /** The tasks listed (all when `showAll`, else the first [[visibleTaskLimit]]) and how many more are hidden behind "Mostra altri N task". */
  def visibleTasks[A](tasks: List[A], showAll: Boolean): (List[A], Int) =
    if showAll || tasks.size <= visibleTaskLimit then (tasks, 0) else (tasks.take(visibleTaskLimit), tasks.size - visibleTaskLimit)

  // ---- View --------------------------------------------------------------------------------------

  private def employeeName(id: Option[UUID], lookups: Lookups): String =
    id.fold("—")(value => lookups.employees.getOrElse(value, Formats.shortId(value)))

  private def deadlineText(m: ManufacturingResponse, today: String): HtmlElement =
    val shown = DayText.long(DayText.dayOf(m.completionDate))
    if isOverdue(m, today) then span(cls := "rounded bg-amber-50 px-1.5 py-0.5 font-medium text-amber-800", s"Entro $shown · scaduta")
    else span(s"Entro ${orDash(shown)}")

  /** One task: two lines on a phone (name and status, then employee and hours), one row from `sm` up. */
  private def taskItem(t: ScheduledTaskDto, lookups: Lookups): HtmlElement =
    li(
      cls := "flex flex-col gap-1 py-1.5 sm:flex-row sm:items-center sm:gap-3",
      div(
        cls := "flex min-w-0 items-center justify-between gap-2 sm:w-2/5 sm:justify-start",
        span(cls := "truncate font-medium text-slate-700", lookups.tasks.getOrElse(t.taskId, Formats.shortId(t.taskId))),
        span(cls := "shrink-0 sm:hidden", statusBadge(t.status)),
      ),
      // One line on a phone; from `sm` up its children join the row (`contents`).
      div(
        cls := "flex min-w-0 items-center gap-3 sm:contents",
        span(
          cls := "max-w-[40%] shrink-0 truncate text-slate-500 sm:w-1/5 sm:max-w-none",
          title := "Dipendente del task",
          employeeName(t.preferredEmployeeId, lookups),
        ),
        div(
          cls := "min-w-0 flex-1",
          progressBar(
            Signal.fromValue(Some((t.completedMinutes.getOrElse(0), t.expectedMinutes))),
            "bg-slate-200",
            "Ore svolte / ore previste del task",
          ),
        ),
      ),
      span(cls := "hidden shrink-0 sm:inline", statusBadge(t.status)),
    )

  /** The tasks of `m`, the first [[visibleTaskLimit]] unless `showAll`, with the "Mostra altri N task" / "Mostra meno" toggle running `onToggle`. */
  private def taskList(m: ManufacturingResponse, lookups: Lookups, showAll: Signal[Boolean], onToggle: () => Unit): HtmlElement =
    val listId = s"order-summary-tasks-${m.id}"
    div(
      ul(
        idAttr := listId,
        cls := "divide-y divide-slate-100 border-l-2 border-slate-200 pl-3 text-xs",
        children <-- showAll.map(all => visibleTasks(m.tasks, all)._1.map(taskItem(_, lookups))),
      ),
      Option.when(m.tasks.size > visibleTaskLimit)(
        button(
          tpe := "button",
          cls := s"$btnLink min-h-10 pl-3 text-xs md:min-h-0",
          aria.controls := listId,
          aria.expanded <-- showAll,
          child.text <-- showAll.map(all => if all then "Mostra meno" else s"Mostra altri ${m.tasks.size - visibleTaskLimit} task"),
          onClick --> (_ => onToggle()),
        ),
      ),
    )

  private def manufacturingItem(m: ManufacturingResponse, lookups: Lookups, today: String, allTasks: Var[Set[UUID]]): HtmlElement =
    li(
      cls := "space-y-2 px-3 py-2.5",
      div(
        cls := "flex flex-wrap items-center gap-x-2 gap-y-1",
        span(cls := "font-semibold text-slate-800", m.code),
        nameOf(m, lookups.manufacturings).map(name => span(cls := "min-w-0 truncate text-slate-600", title := name, name)),
        OrderFormView.quantityBadge(m.quantity),
        statusBadge(m.status),
      ),
      div(
        cls := "flex flex-wrap items-center gap-x-4 gap-y-1 text-xs text-slate-500",
        deadlineText(m, today),
        span(span(cls := "text-slate-400", "Dipendente preferito: "), employeeName(m.preferredEmployeeId, lookups)),
      ),
      progressBar(Signal.fromValue(Some(progressOf(m))), "bg-slate-200", "Ore svolte / ore previste della lavorazione"),
      if m.tasks.isEmpty then p(cls := "text-xs text-slate-400", "Nessun task.")
      else
        taskList(
          m,
          lookups,
          allTasks.signal.map(_.contains(m.id)).distinct,
          () => allTasks.update(open => if open.contains(m.id) then open - m.id else open + m.id),
        ),
    )

  /**
   * The summary of `order` as DOM id `panelId`, with names from `lookups` and deadlines compared with `today` (`yyyy-MM-dd`). The footer shows the
   * materials cost (when above zero) and the `openLabel` button ("Modifica" / "Dettagli") running `onOpen`.
   */
  def apply(order: OrderResponse, lookups: Signal[Lookups], today: String, openLabel: String, onOpen: () => Unit): HtmlElement =
    // The manufacturings listing all their tasks; kept here so a reload of the names does not fold them back.
    val allTasks = Var(Set.empty[UUID])
    div(
      cls := "space-y-3 bg-slate-50 px-4 py-3 text-sm",
      if order.manufacturings.isEmpty then emptyState("Nessuna lavorazione in questo ordine.")
      else
        ul(
          cls := "divide-y divide-slate-200 rounded-md border border-slate-200 bg-white",
          aria.label := s"Lavorazioni dell'ordine ${order.number}",
          children <-- lookups.map(names => order.manufacturings.map(manufacturingItem(_, names, today, allTasks))),
        )
      ,
      div(
        cls := "flex flex-wrap items-center justify-between gap-2 text-xs text-slate-500",
        if hasMaterialsCost(order.materialsCost) then
          span("Costo materiali: ", span(cls := "font-semibold tabular-nums text-slate-800", WarehouseFormats.formatEuro(order.materialsCost)))
        else span(),
        button(tpe := "button", cls := s"$btnSmall min-h-10 md:min-h-0", openLabel, onClick --> (_ => onOpen())),
      ),
    )
  end apply
end OrderSummaryPanel
