package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.scalajs.js.timers.{ clearInterval, setInterval, SetIntervalHandle }

import io.github.nicolasfara.rstmanager.api.Dtos.*

import com.raquo.laminar.api.L.*
import com.raquo.laminar.nodes.ChildNode
import io.gitbub.nicolasfara.rstmanager.Equality.given
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.auth.{ AuthService, Role }
import io.gitbub.nicolasfara.rstmanager.ui.Components.*
import io.gitbub.nicolasfara.rstmanager.ui.ManufacturingDetailView.ManufacturingTarget
import io.gitbub.nicolasfara.rstmanager.ui.PlanningBoard.{ delayAmount, diagnostics, urgencyFor, CompletedRow, Urgency }
import io.gitbub.nicolasfara.rstmanager.ui.PlanningLookups.ManufacturingContext
import io.gitbub.nicolasfara.rstmanager.ui.PlanningTaskView.TaskTarget
import io.gitbub.nicolasfara.rstmanager.ui.employees.CompanyCalendarView

/**
 * Work-planning board: the current plan shown as day columns of task→employee slices, plus a section of completed tasks that can be brought back into
 * planning. This is the focus screen of the app.
 *
 * There is no manual "recalculate" control: the backend recomputes the plan on every order/workforce change, and this page converges on the new plan
 * through the global [[AppBus]] refreshes and a silent poll while it stays mounted. A refreshed plan updates the board in place: the filter bar is
 * built once (it keeps the focus while the user types) and the day columns keep the cards of the slices still shown.
 */
object PlanningPage:

  /** Interval of the silent background poll that keeps the plan fresh while the page is open. */
  private val pollIntervalMs = 15000

  /** The page shown in place of the board: one planning task, or a whole manufacturing with its task graph. */
  private enum Detail derives CanEqual:
    case Task(target: TaskTarget)
    case Manufacturing(target: ManufacturingTarget)

  /** The manufacturing page of the task page's manufacturing (same labels, so its header is complete at once). */
  private def manufacturingOf(context: PlanningTaskView.TaskContext): ManufacturingTarget =
    ManufacturingTarget(context.orderId, context.manufacturingId, context.orderNumber, context.manufacturingCode, context.customerName)

  def apply(): HtmlElement =
    // ---- Task / manufacturing page: shown in place of the board, which stays mounted (week, filters and scroll are kept) ---
    val detailView = SubView[Detail]()
    def openTask(target: TaskTarget): Unit = detailView.open(Detail.Task(target))
    def openManufacturing(target: ManufacturingTarget): Unit = detailView.open(Detail.Manufacturing(target))

    val weekIndex = Var(0)

    // Private poll tick: only planningData re-fetches on the background poll.
    // ordersData/employeesData/tasksData use their own domain ticks so they react to mutations
    // from other pages, but they are NOT re-fetched on every silent planning poll.
    val pollTick = Var(0)
    val planningTick: Signal[Any] = AppBus.planningTicks.combineWith(pollTick.signal)

    val planningData = loadable(planningTick)(() => ApiClient.currentPlanning())
    val ordersData = loadable(AppBus.ordersTicks)(() => ApiClient.listActiveOrders())
    val employeesData = loadable(AppBus.employeesTicks)(() => ApiClient.listEmployees())
    val customersData = loadable(AppBus.customersTicks)(() => ApiClient.listCustomers())
    val tasksData = loadable(AppBus.tasksTicks)(() => ApiClient.listTasks())
    val catalogData = loadable(AppBus.manufacturingsTicks)(() => ApiClient.listManufacturingCatalog())
    // Material requirements of the open orders: they change with the orders (demand) and with the warehouse (stock, consumption of completed work).
    val requirementsData =
      loadable(AppBus.ordersTicks.combineWith(AppBus.warehouseTicks))(() => ApiClient.materialRequirements(None))
    val shortagesBySlice: Signal[Map[(UUID, UUID), List[MaterialShortages.SliceShortage]]] =
      requirementsData.loadedOr(Map.empty[(UUID, UUID), List[MaterialShortages.SliceShortage]])(MaterialShortages.bySlice)
    val closuresList: Signal[List[ClosureResponse]] =
      loadable(AppBus.calendarTicks)(() => ApiClient.listClosures()).loadedOr(List.empty[ClosureResponse])(identity)

    val ordersList: Signal[List[OrderResponse]] = ordersData.loadedOr(List.empty[OrderResponse])(identity)
    val employeeNames: Signal[Map[UUID, String]] = employeesData.loadedOr(Map.empty[UUID, String])(_.map(e => e.id -> Names.employee(e)).toMap)
    val employeeOptions: Signal[List[(String, String)]] =
      employeesData.loadedOr(List("" -> "—"))(Names.employeeOptions(_, "— auto (pianificazione sceglie) —"))
    // Customer id -> "Nome Cognome" (the planning names the person, also for a business customer).
    val customerNames: Signal[Map[UUID, String]] =
      customersData.loadedOr(Map.empty[UUID, String])(_.map(c => c.id -> s"${c.name} ${c.surname}").toMap)
    // Catalog task id -> task name (from the task catalog).
    val catalogNames: Signal[Map[UUID, String]] = tasksData.loadedOr(Map.empty[UUID, String])(_.map(t => t.id -> t.name).toMap)
    // What the cards resolve the ids of a slice with, built in one pass when the orders or the names change.
    val lookups: Signal[PlanningLookups] =
      ordersList
        .combineWith(customerNames, catalogNames, employeeNames)
        .map((orders, customers, names, employees) => PlanningLookups.build(orders, customers, names, employees))
        .distinct
    // Order id -> "Nome Cognome" of the customer the order belongs to.
    val orderCustomerNames: Signal[Map[UUID, String]] = lookups.map(_.customerNames).distinct

    /** What the task page needs to describe a task, sampled when it opens (the page keeps that snapshot). */
    def taskContext(
        ctx: ManufacturingContext,
        task: ScheduledTaskDto,
        lk: PlanningLookups,
        shortages: Map[(UUID, UUID), List[MaterialShortages.SliceShortage]],
    ): PlanningTaskView.TaskContext =
      PlanningTaskView.TaskContext(
        ctx.order.id,
        ctx.order.number,
        lk.customerNames.get(ctx.order.id),
        ctx.manufacturing.id,
        ctx.manufacturing.code,
        ctx.manufacturing.description.map(_.trim.nn).filter(_.nonEmpty),
        ctx.manufacturing.completionDate,
        task,
        lk.catalogNames.getOrElse(task.taskId, Formats.shortId(task.taskId)),
        ctx.manufacturing.quantity,
        shortages.get((ctx.order.id, ctx.manufacturing.id)).map(MaterialShortages.sliceTitle),
      )

    /** "Riattiva" on a completed task (table row or mobile card): opens its reactivation page. */
    def reactivateButton(row: CompletedRow, extraCls: String): HtmlElement =
      button(
        tpe := "button",
        cls := s"$btnSmall $extraCls",
        "Riattiva",
        onClick.compose(_.sample(lookups, shortagesBySlice)) --> { (lk, shortages) =>
          openTask(TaskTarget.Reactivate(taskContext(ManufacturingContext(row.order, row.manufacturing), row.task, lk, shortages)))
        },
      )

    // ---- The plan --------------------------------------------------------------------------------
    // The day columns of the latest loaded plan (none while loading or after a failure), and the weeks they fall in: weeks come from the whole plan,
    // so filtering never removes a week from the navigation.
    val planDays: Signal[List[(String, List[ScheduledTaskSliceDto])]] =
      planningData.loadedOr(List.empty[(String, List[ScheduledTaskSliceDto])])(PlanningBoard.dayColumns).distinct
    val planSize: Signal[Int] = planDays.map(_.map(_._2.size).sum).distinct
    val weeks: Signal[List[String]] = planDays.map(days => PlanningBoard.weeksOf(days.map(_._1))).distinct

    // ---- Board filters ---------------------------------------------------------------------------
    val boardFilter = Var(PlanningFilter.empty)
    // Every slice with what it is filtered on (see [[PlanningLookups.keysOf]]), computed when the plan or the lookups change, not on every keystroke.
    val keyedDays: Signal[List[(String, List[(ScheduledTaskSliceDto, PlanningFilter.Keys)])]] =
      planDays.combineWith(lookups).map((days, lk) => days.map((day, slices) => day -> slices.map(slice => slice -> lk.keysOf(slice))))
    val planKeys: Signal[List[PlanningFilter.Keys]] = keyedDays.map(_.flatMap(_._2.map(_._2)))
    val filteredByDate: Signal[Map[String, List[ScheduledTaskSliceDto]]] =
      keyedDays
        .combineWith(boardFilter.signal)
        .map { (days, filter) =>
          val matches = filter.matcher
          days.map((day, keyed) => day -> keyed.collect { case (slice, keys) if matches(keys) => slice }).toMap
        }
        .distinct
    val matching: Signal[Int] = filteredByDate.map(_.values.map(_.size).sum)
    val catalogTaskLabels: Signal[Map[String, String]] = catalogNames.map(_.map((id, name) => id.toString -> name))
    val employeeLabels: Signal[Map[String, String]] = employeeNames.map(_.map((id, name) => id.toString -> name))
    val manufacturingLabels: Signal[Map[String, String]] =
      catalogData.loadedOr(Map.empty[String, String])(_.map(entry => entry.code -> s"${entry.code} · ${entry.name}").toMap)

    // ---- Board -----------------------------------------------------------------------------------

    /** The "material to order" cart icon of a slice short of material, `label` naming the materials and what is missing. */
    def cartIcon(label: String): HtmlElement =
      span(
        cls := "inline-flex shrink-0 items-center rounded-full bg-amber-100 p-0.5 text-amber-700",
        role := "img",
        title := label,
        aria.label := label,
        svg.svg(
          svg.cls := "h-3.5 w-3.5",
          svg.viewBox := "0 0 24 24",
          svg.fill := "none",
          svg.stroke := "currentColor",
          svg.strokeWidth := "2",
          svg.strokeLineCap := "round",
          svg.strokeLineJoin := "round",
          aria.hidden := true,
          svg.circle(svg.cx := "9", svg.cy := "20", svg.r := "1.5"),
          svg.circle(svg.cx := "18", svg.cy := "20", svg.r := "1.5"),
          svg.path(svg.d := "M2 3h3l2.7 12.1a1 1 0 0 0 1 .9h9.6a1 1 0 0 0 1-.8L21 7H6"),
        ),
      )

    def sliceCard(slice: ScheduledTaskSliceDto): HtmlElement =
      val context: Signal[Option[ManufacturingContext]] = lookups.map(_.contexts.get(slice.manufacturingId))
      // Urgency (card colour + badge) derived from the slice day vs its manufacturing deadline.
      val urgency: Signal[Urgency] =
        context.map(ctx => urgencyFor(ctx.flatMap(c => Formats.daysUntil(slice.day, c.manufacturing.completionDate))))
      // The task's overall progress: (completed, expected) hours.
      val progress: Signal[Option[(Int, Int)]] =
        lookups.map(_.tasks.get(slice.taskId).map(task => (task.completedMinutes.getOrElse(0), task.expectedMinutes)))
      val manufacturingCode: Signal[String] = context.map(_.fold(Formats.shortId(slice.manufacturingId))(_.manufacturing.code))
      val manufacturingDescription: Signal[Option[String]] =
        context.map(_.flatMap(_.manufacturing.description).map(_.trim.nn).filter(_.nonEmpty))
      val taskName: Signal[String] = lookups.map(_.taskNames.getOrElse(slice.taskId, Formats.shortId(slice.taskId)))
      val customerName: Signal[Option[String]] = lookups.map(_.customerNames.get(slice.orderId))
      val employeeName: Signal[String] =
        lookups.map(_.employeeNames.getOrElse(slice.candidateEmployee.employeeId, Formats.shortId(slice.candidateEmployee.employeeId)))
      val deadlineHint: Signal[String] = context.map(
        _.fold("Consegna lavorazione non disponibile")(c => s"Consegna lavorazione: ${Formats.date(c.manufacturing.completionDate)}"),
      )
      val shortages: Signal[Option[List[MaterialShortages.SliceShortage]]] = shortagesBySlice.map(_.get((slice.orderId, slice.manufacturingId)))
      val openSlice = Observer[(PlanningLookups, Map[(UUID, UUID), List[MaterialShortages.SliceShortage]])] { (lk, missing) =>
        for
          ctx <- lk.contexts.get(slice.manufacturingId)
          task <- ctx.manufacturing.tasks.find(_.id == slice.taskId)
        do openTask(TaskTarget.Progress(taskContext(ctx, task, lk, missing), ctx.manufacturing.preferredEmployeeId, slice.day))
      }
      // Only an Operator can update a task: for a Viewer the card is plain content (UI gating is cosmetic, the server enforces it). The whole
      // card opens the task page on a click; for the keyboard and screen readers the button is the task row below (a card with role "button"
      // could not contain the manufacturing-code button), whose activation reaches this handler as a bubbling click.
      val canUpdate = AuthService.currentHasRole(Role.Operator)
      val interactive: Modifier[HtmlElement] =
        if !canUpdate then emptyMod
        else
          List(
            cls := "cursor-pointer transition hover:shadow-md hover:ring-1 hover:ring-slate-300",
            onClick.compose(_.sample(lookups, shortagesBySlice)) --> openSlice,
          )
      val taskRowContent: Modifier[HtmlElement] = List(
        cls := "mt-2 flex w-full items-center justify-between gap-2 rounded-md bg-white/70 px-2 py-1 text-left text-xs",
        span(
          cls := "flex min-w-0 items-baseline gap-1",
          span(cls := "shrink-0 text-slate-400", "Task"),
          span(cls := "truncate font-medium text-slate-700", title <-- taskName, child.text <-- taskName),
        ),
        span(
          cls := "shrink-0 font-semibold tabular-nums text-slate-700",
          title := "Ore pianificate in questo giorno",
          s"${Formats.duration(slice.candidateEmployee.assignedMinutes)}h",
        ),
      )
      // Task (secondary): name + hours assigned to this slice; the card's button for an Operator.
      val taskRow: HtmlElement =
        if !canUpdate then div(taskRowContent)
        else
          button(
            tpe := "button",
            cls := "focus:outline-none focus-visible:ring-2 focus-visible:ring-slate-500",
            // The cart icon of the card is not read out with the row, so the shortage is part of the label.
            aria.label <-- manufacturingCode.combineWith(taskName, shortages).map { (code, task, missing) =>
              s"Lavorazione $code, task $task: aggiorna avanzamento" + missing.fold("")(list => s". ${MaterialShortages.sliceTitle(list)}")
            },
            taskRowContent,
          )
      div(
        cls := "group rounded-lg border border-l-4 p-2.5",
        cls <-- urgency.map(_.cardCls),
        interactive,
        // Order number (context) + urgency badge vs the manufacturing deadline
        div(
          cls := "flex items-center justify-between gap-2",
          span(
            cls := "truncate text-[11px] font-medium uppercase tracking-wide text-slate-500",
            child.text <-- lookups.map(lk => s"Ordine ${lk.orderNumber(slice.orderId)}"),
          ),
          span(
            cls := "flex shrink-0 items-center gap-1",
            child.maybe <-- shortages.map(_.map(list => cartIcon(MaterialShortages.sliceTitle(list)))),
            child <-- urgency.map { u =>
              if u.label.isEmpty then emptyNode
              else span(cls := s"shrink-0 rounded-full px-1.5 py-0.5 text-[10px] font-semibold ${u.labelCls}", title <-- deadlineHint, u.label)
            },
          ),
        ),
        // Customer of the order, on its own line so it is never cut off
        child.maybe <-- customerName.map(
          _.map(name => div(cls := "break-words text-xs leading-tight text-slate-600", title := s"Cliente: $name", name)),
        ),
        // Manufacturing (prominent): code + optional description. The code opens the manufacturing page (task graph) for every role; it
        // stops the click so the card does not open the task page as well.
        button(
          tpe := "button",
          cls := "mt-1 block max-w-full truncate rounded-sm text-left text-base font-bold leading-tight text-slate-900 underline-offset-2",
          cls := "hover:underline focus:outline-none focus-visible:ring-2 focus-visible:ring-slate-500",
          title <-- manufacturingCode.map(code => s"Apri la lavorazione $code"),
          child.text <-- manufacturingCode,
          onClick.stopPropagation.compose(_.sample(lookups)) --> { lk =>
            lk.contexts.get(slice.manufacturingId).foreach { ctx =>
              openManufacturing(
                ManufacturingTarget(ctx.order.id, ctx.manufacturing.id, ctx.order.number, ctx.manufacturing.code, lk.customerNames.get(ctx.order.id)),
              )
            }
          },
        ),
        child.maybe <-- manufacturingDescription.map(
          _.map(desc => div(cls := "mt-0.5 truncate text-xs text-slate-500", title := desc, desc)),
        ),
        taskRow,
        // Task progress: thin bar + completed/total hours, green once the estimate is covered
        div(cls := "mt-2", progressBar(progress, "bg-white/80", "Ore svolte / ore totali del task")),
        // Employee assignment + projected remaining hours
        div(
          cls := "mt-2 flex items-center justify-between gap-2 border-t border-white/60 pt-1.5 text-xs",
          span(
            cls := "flex min-w-0 items-center gap-1 text-slate-600",
            span(cls := "text-slate-400", aria.hidden := true, "◍"),
            span(cls := "truncate", title <-- employeeName, child.text <-- employeeName),
          ),
          span(
            cls := "shrink-0 tabular-nums text-slate-400",
            title := "Ore residue del task dopo questo giorno",
            s"resta ${Formats.duration(slice.remainingMinutesAfterSlice)}h",
          ),
        ),
      )
    end sliceCard

    // A company closure day is dimmed and labelled with its reason; the planner leaves it empty (the closure wins over any override). The cards are
    // keyed by slice, so a refresh or a filter keeps the cards still shown and only adds or removes the others.
    def dayColumn(day: String, slices: Signal[List[ScheduledTaskSliceDto]]): HtmlElement =
      val closure: Signal[Option[ClosureResponse]] = closuresList.map(CompanyCalendarView.closureOn(day, _)).distinct
      div(
        cls := "min-w-0 rounded-md",
        cls <-- closure.map(c => if c.isDefined then "bg-slate-100/70" else "bg-transparent"),
        div(
          cls := "mb-2 flex items-baseline justify-between border-b border-slate-200 pb-1",
          span(cls := "text-sm font-semibold text-slate-700", Formats.date(day)),
          child.maybe <-- slices.map(_.size).distinct.map(count => Option.when(count > 0)(span(cls := "text-xs text-slate-400", s"$count"))),
        ),
        child.maybe <-- closure.map(
          _.map(c => div(cls := "px-1 py-2 text-center", badge(s"Chiusura aziendale · ${c.reason}", "bg-slate-200 text-slate-600 border-slate-300"))),
        ),
        div(
          cls := "space-y-2",
          children <-- slices.map(PlanningBoard.withOccurrence).split(keyed => keyed)((keyed, _, _) => sliceCard(keyed._1)),
        ),
        child.maybe <-- slices
          .map(_.isEmpty)
          .distinct
          .combineWith(closure)
          .map((none, c) => Option.when(none && c.isEmpty)(div(cls := "py-4 text-center text-xs text-slate-300", "—"))),
      )
    end dayColumn

    /**
     * Free-text search plus searchable employee / task / manufacturing selects over the values present in the plan, with a reset and a count of the
     * matching slices. Built once for the page: a refreshed plan updates its options and count, never the controls themselves.
     */
    def filterBar(): HtmlElement =
      def filterSelect(
          labelText: String,
          anyLabel: String,
          labels: Signal[Map[String, String]],
          keyOf: PlanningFilter.Keys => String,
          valueOf: PlanningFilter => String,
          withValue: (PlanningFilter, String) => PlanningFilter,
      ): HtmlElement =
        field(
          labelText,
          searchableSelect(
            boardFilter.signal.map(valueOf),
            Observer[String](value => boardFilter.update(withValue(_, value))),
            planKeys.combineWith(labels, boardFilter.signal).map { (keys, names, filter) =>
              PlanningFilter
                .options(anyLabel, keys.map(keyOf), valueOf(filter), value => names.getOrElse(value, value.take(8)))
                .map((value, labelText) => (value, labelText, labelText))
            },
            s"Cerca ${labelText.toLowerCase}…",
            30,
          ),
        )
      div(
        cls := "mb-4 flex flex-wrap items-end gap-3 border-b border-slate-100 pb-4",
        div(
          cls := "grid w-full grid-cols-1 gap-3 sm:grid-cols-2 lg:w-auto lg:flex-1 xl:grid-cols-4",
          field(
            "Cerca",
            textInput(
              boardFilter.signal.map(_.query),
              Observer[String](text => boardFilter.update(_.copy(query = text))),
              "Ordine, cliente, lavorazione, task, dipendente…",
              "search",
            ),
          ),
          filterSelect("Dipendente", "Tutti i dipendenti", employeeLabels, _.employeeId, _.employeeId, (f, v) => f.copy(employeeId = v)),
          filterSelect("Task", "Tutti i task", catalogTaskLabels, _.taskId, _.taskId, (f, v) => f.copy(taskId = v)),
          filterSelect(
            "Lavorazione",
            "Tutte le lavorazioni",
            manufacturingLabels,
            _.manufacturingCode,
            _.manufacturingCode,
            (f, v) => f.copy(manufacturingCode = v),
          ),
        ),
        child <-- boardFilter.signal.map(_.isEmpty).distinct.map { unfiltered =>
          if unfiltered then emptyNode
          else
            div(
              cls := "flex items-center gap-3",
              span(
                cls := "text-xs tabular-nums text-slate-500",
                aria.live := "polite",
                child.text <-- matching.combineWith(planSize).map((n, total) => s"$n di $total task pianificati"),
              ),
              button(tpe := "button", cls := btnGhost, "Azzera filtri", onClick --> (_ => boardFilter.set(PlanningFilter.empty))),
            )
        },
      )
    end filterBar

    // The week shown: the one picked, clamped into the weeks of the plan.
    val shownIndex: Signal[Int] = weekIndex.signal.combineWith(weeks.map(_.size)).map((i, total) => math.max(0, math.min(i, total - 1))).distinct
    val shownWeek: Signal[Option[String]] = weeks.combineWith(shownIndex).map((all, i) => all.lift(i)).distinct

    /** The day columns (Monday to Friday) of the shown week, each one kept while the week stays the same. */
    def weekGrid(): HtmlElement =
      div(
        cls := "grid grid-cols-1 sm:grid-cols-2 md:grid-cols-3 lg:grid-cols-4 xl:grid-cols-5 gap-4",
        children <-- shownWeek
          .map(_.fold(List.empty[String])(Formats.weekDays))
          .split(day => day)((day, _, _) => dayColumn(day, filteredByDate.map(_.getOrElse(day, Nil)).distinct)),
      )

    /** The week grid, with the navigation between the weeks when the plan spans more than one. */
    def weekNavigation(): HtmlElement =
      val totalWeeks = weeks.map(_.size).distinct
      val weekRangeLabel: Signal[String] = shownWeek.map(_.fold("") { week =>
        val wd = Formats.weekDays(week)
        s"${Formats.date(wd.head)} – ${Formats.date(wd.last)}"
      })
      div(
        cls := "space-y-3",
        child.maybe <-- totalWeeks.map(_ > 1).distinct.map { several =>
          Option.when(several)(
            div(
              cls := "flex items-center justify-between gap-4",
              button(
                tpe := "button",
                cls := s"$btnSmall disabled:opacity-40 disabled:cursor-not-allowed",
                "← Settimana prec.",
                disabled <-- shownIndex.map(_ <= 0),
                onClick --> (_ => weekIndex.update(i => math.max(0, i - 1))),
              ),
              div(
                cls := "flex flex-col items-center gap-0.5",
                span(cls := "text-sm font-semibold text-slate-700", child.text <-- weekRangeLabel),
                span(
                  cls := "text-xs text-slate-400",
                  child.text <-- shownIndex.combineWith(totalWeeks).map((i, total) => s"Settimana ${i + 1} di $total"),
                ),
              ),
              button(
                tpe := "button",
                cls := s"$btnSmall disabled:opacity-40 disabled:cursor-not-allowed",
                "Settimana succ. →",
                disabled <-- shownIndex.combineWith(totalWeeks).map((i, total) => i >= total - 1),
                onClick.compose(_.sample(totalWeeks)) --> (total => weekIndex.update(i => math.min(total - 1, i + 1))),
              ),
            ),
          )
        },
        weekGrid(),
      )
    end weekNavigation

    def noMatch(): HtmlElement =
      div(
        cls := "space-y-2",
        emptyState("Nessun task pianificato corrisponde ai filtri o alla ricerca."),
        div(
          cls := "text-center",
          button(tpe := "button", cls := btnGhost, "Azzera filtri", onClick --> (_ => boardFilter.set(PlanningFilter.empty))),
        ),
      )

    /** The board of the loaded plan: the filters, then the week grid (or why nothing is shown). */
    def boardView(): HtmlElement =
      div(
        child <-- planDays.map(_.isEmpty).distinct.map { none =>
          if none then
            emptyState("Nessun task pianificato. La pianificazione si ricalcola automaticamente quando ordini, task o forza lavoro cambiano.")
          else
            div(
              filterBar(),
              child <-- matching.map(_ == 0).distinct.map(empty => if empty then noMatch() else weekNavigation()),
            )
        },
      )

    // ---- Diagnostics -----------------------------------------------------------------------------
    def delayMetric(label: String, value: String): HtmlElement =
      span(
        cls := "inline-flex min-w-0 items-baseline gap-1 rounded-md bg-white/70 px-1.5 py-0.5 text-[11px] leading-tight",
        span(cls := "shrink-0 text-slate-400", label),
        span(cls := "truncate font-medium text-slate-700", value),
      )

    def datePair(fromLabel: String, fromIso: String, toLabel: String, toIso: String): HtmlElement =
      div(
        cls := "flex flex-wrap items-center gap-x-2 gap-y-1 rounded-md bg-white/75 px-2 py-1 text-[11px] leading-tight",
        span(cls := "font-medium text-slate-500", fromLabel),
        span(cls := "tabular-nums text-slate-700", Formats.date(fromIso)),
        span(cls := "text-slate-300", "->"),
        span(cls := "font-medium text-slate-500", toLabel),
        span(cls := "tabular-nums font-semibold text-slate-900", Formats.date(toIso)),
      )

    // Delays of the current plan, grouped by order (see [[PlanningDelays]]); outside the plan's reloads, so the search keeps its focus across them.
    val delayGroups: Signal[List[PlanningDelays.DelayGroup]] =
      planningData
        .loadedOr((List.empty[DelayedOrderDto], List.empty[DelayedManufacturingDto])) { state =>
          val (orderDelays, manufacturingDelays, _, _) = diagnostics(state)
          (orderDelays, manufacturingDelays)
        }
        .combineWith(lookups.map(_.orders).distinct)
        .map((orderDelays, manufacturingDelays, orders) => PlanningDelays.groups(orderDelays, manufacturingDelays, orders))
        .distinct
    val delayQuery = Var("")
    val delayPager = Pagination(Paging.pageSizes.min)
    val delaySearchFields: Signal[PlanningDelays.DelayGroup => List[String]] =
      orderCustomerNames.map(names => group => PlanningDelays.searchFields(group, names.get(group.orderId)))

    /** A late manufacturing inside its order card: a button opening the manufacturing page. */
    def delayedManufacturingRow(group: PlanningDelays.DelayGroup, late: PlanningDelays.ManufacturingDelay, customer: Option[String]): HtmlElement =
      val code = late.manufacturing.map(_.code).getOrElse(Formats.shortId(late.delay.manufacturingId))
      val orderNumber = group.order.map(_.number).getOrElse(Formats.shortId(group.orderId))
      button(
        tpe := "button",
        cls := "block w-full rounded-md border border-orange-200 bg-white px-2 py-1.5 text-left transition hover:border-orange-300 hover:shadow-sm",
        cls := "focus:outline-none focus-visible:ring-2 focus-visible:ring-slate-500",
        title := s"Apri la lavorazione $code",
        div(
          cls := "flex items-start justify-between gap-2",
          div(
            cls := "min-w-0 flex-1",
            div(
              cls := "flex flex-wrap items-baseline gap-x-2 gap-y-0.5",
              span(cls := "text-[11px] font-semibold uppercase tracking-wide text-orange-700", "Lavorazione"),
              span(cls := "min-w-0 break-words text-sm font-semibold leading-snug text-slate-900 underline-offset-2", code),
            ),
            late.manufacturing
              .flatMap(_.description)
              .map(_.trim.nn)
              .filter(_.nonEmpty)
              .map(description => div(cls := "mt-0.5 truncate text-xs leading-snug text-slate-600", description)),
          ),
          span(
            cls := "shrink-0 rounded-full bg-orange-100 px-2 py-0.5 text-[11px] font-semibold text-orange-800",
            delayAmount(late.delay.expectedCompletionDate, late.delay.computedCompletionDate),
          ),
        ),
        div(cls := "mt-1.5", datePair("Deadline", late.delay.expectedCompletionDate, "Stima", late.delay.computedCompletionDate)),
        onClick --> (_ => openManufacturing(ManufacturingTarget(group.orderId, late.delay.manufacturingId, orderNumber, code, customer))),
      )
    end delayedManufacturingRow

    /** One order of the delays: its own delay (or "Consegna in orario" when only manufacturings are late), then its late manufacturings. */
    def delayGroupCard(group: PlanningDelays.DelayGroup, customer: Option[String]): HtmlElement =
      val order = group.order
      div(
        cls := "rounded-md border border-amber-200 bg-white/80 p-2 shadow-sm",
        div(
          cls := "flex items-start justify-between gap-2",
          div(
            cls := "min-w-0 flex-1",
            div(
              cls := "flex flex-wrap items-baseline gap-x-2 gap-y-0.5",
              span(cls := "text-[11px] font-semibold uppercase tracking-wide text-amber-700", "Ordine"),
              span(
                cls := "min-w-0 break-words text-sm font-semibold leading-snug text-slate-900",
                order.map(_.number).getOrElse(Formats.shortId(group.orderId)),
              ),
            ),
            customer.map(name => div(cls := "mt-0.5 break-words text-xs leading-snug text-slate-600", name)),
            order.flatMap(_.description).map(description => div(cls := "mt-0.5 break-words text-xs leading-snug text-slate-500", description)),
          ),
          group.orderDelay match
            case Some(delay) =>
              span(
                cls := "shrink-0 rounded-full bg-amber-100 px-2 py-0.5 text-[11px] font-semibold text-amber-800",
                delayAmount(delay.expectedDeliveryDate, delay.promisedDeliveryDate),
              )
            case None => badge("Consegna in orario", "shrink-0 bg-slate-50 text-slate-600 border-slate-200"),
        ),
        div(
          cls := "mt-2 flex flex-wrap gap-1.5",
          delayMetric("Stato", order.map(o => OrderStatus.label(o.status)).getOrElse("Non trovato")),
          delayMetric("Priorità", order.map(o => OrderFormView.priorityLabel(o.priority)).getOrElse("—")),
          delayMetric(
            "Lavorazioni in ritardo",
            order.fold(group.manufacturings.size.toString)(o => s"${group.manufacturings.size} di ${o.manufacturings.size}"),
          ),
        ),
        group.orderDelay.map(delay =>
          div(cls := "mt-2", datePair("Deadline", delay.expectedDeliveryDate, "Pianificata", delay.promisedDeliveryDate)),
        ),
        if group.manufacturings.isEmpty then emptyNode
        else ul(cls := "mt-2 space-y-1.5", group.manufacturings.map(late => li(delayedManufacturingRow(group, late, customer)))),
      )
    end delayGroupCard

    val delaysSection: HtmlElement =
      div(
        child <-- delayGroups.map(_.isEmpty).distinct.map { none =>
          if none then emptyNode
          else
            card(
              cls := "overflow-hidden border-amber-200 bg-amber-50/50",
              div(
                cls := "flex flex-wrap items-center justify-between gap-2 border-b border-amber-200/70 bg-amber-100/50 px-3 py-2",
                div(cls := "text-sm font-semibold text-amber-900", "Ritardi da verificare"),
                div(
                  cls := "flex items-center gap-2 text-xs text-amber-800",
                  span(
                    cls := "rounded-full bg-amber-200/70 px-2 py-0.5 font-semibold text-amber-900",
                    title := "Ordini con ritardi",
                    child.text <-- delayGroups.map(_.size.toString),
                  ),
                  span("Ordini oltre la consegna promessa o con lavorazioni oltre la deadline"),
                ),
                div(cls := "w-full sm:w-72", searchBox(delayQuery, "Cerca per ordine, cliente, lavorazione…", delayPager)),
              ),
              searchedPages(delayGroups, delayQuery.signal, delaySearchFields, delayPager, "Nessun ordine in ritardo corrisponde alla ricerca.") {
                groups =>
                  div(
                    child <-- orderCustomerNames.map { customers =>
                      div(
                        cls := "grid grid-cols-1 gap-2 p-2 lg:grid-cols-2 2xl:grid-cols-3",
                        groups.map(group => delayGroupCard(group, customers.get(group.orderId))),
                      )
                    },
                  )
              },
            )
        },
      )

    def panel(title: String, items: List[String], tone: String): ChildNode.Base =
      if items.isEmpty then emptyNode
      else
        card(
          cls := "p-3",
          div(cls := s"text-xs font-semibold uppercase tracking-wide $tone", s"$title (${items.size})"),
          ul(cls := "mt-1 space-y-0.5 text-xs text-slate-600", items.map(item => li(item))),
        )

    def diagnosticsSection(state: PlanningStateDto): HtmlElement =
      val (_, _, unplannedOrders, warnings) = diagnostics(state)
      val unplannedItems = unplannedOrders.flatMap(o => o.blockedTasks.map(t => s"${Formats.shortId(o.orderId)} · ${t.reason.message}"))
      div(
        cls := "grid gap-3 md:grid-cols-2",
        panel("Task non pianificabili", unplannedItems, "text-rose-600"),
        panel("Avvisi", warnings.map(_.message), "text-slate-500"),
        child <-- requirementsData.loadedOr[ChildNode.Base](emptyNode) { response =>
          panel(
            "Materiali da ordinare",
            MaterialShortages.toOrder(response).map(MaterialShortages.toOrderText) ++ MaterialShortages.unknownTexts(response),
            "text-amber-700",
          )
        },
      )

    // ---- Plan section ------------------------------------------------------------------------------
    // Loading, failed or loaded: the loaded plan stays mounted across its refreshes (the poll, the settle ticks), which update it in place.
    val planStatus: Signal[Option[Either[ApiError, Unit]]] = planningData.map(_.map(_.map(_ => ()))).distinct
    val planState: Signal[Option[PlanningStateDto]] = planningData.map(_.flatMap(_.toOption))

    def loadedPlan(): HtmlElement =
      div(
        cls := "space-y-4",
        child <-- planState.map(
          _.fold[ChildNode.Base](emptyNode)(state => panel("Errori di dominio", state.errors.map(e => e.message), "text-rose-600")),
        ),
        card(
          div(
            cls := "border-b border-slate-100 px-4 py-3",
            div(cls := "text-sm font-semibold text-slate-800", "Pianificazione attuale"),
            roleGated(Role.Operator)(
              div(cls := "text-xs text-slate-400", "Clicca un task per aggiornare ore svolte e ore totali, o per segnarlo completato."),
            ),
          ),
          div(cls := "p-4", boardView()),
        ),
        child <-- planState.map(_.fold[ChildNode.Base](emptyNode)(diagnosticsSection)),
      )

    // Silent background poll: only planningData is refreshed (via pollTick, not AppBus.refresh),
    // so the poll does not cascade to orders/employees/tasks on other mounted pages.
    var pollHandle = Option.empty[SetIntervalHandle]

    div(
      onMountUnmountCallback(
        mount = _ => pollHandle = Some(setInterval(pollIntervalMs.toDouble)(pollTick.update(_ + 1))),
        unmount = _ =>
          pollHandle.foreach(clearInterval); pollHandle = None,
      ),
      div(
        cls := "space-y-4",
        detailView.listMods,
        sectionTitle("Pianificazione dei lavori"),
        PlanningSimulator(catalogData),
        delaysSection,
        div(
          child <-- planStatus.map {
            case None => spinner
            case Some(Left(err)) => errorBanner(err)
            case Some(Right(_)) => loadedPlan()
          },
        ),
        PlanningCompletedTasks(ordersList, catalogNames, reactivateButton),
      ),
      detailView.page {
        case Detail.Task(target) =>
          val context = target match
            case TaskTarget.Progress(ctx, _, _) => ctx
            case TaskTarget.Reactivate(ctx) => ctx
          PlanningTaskView(
            target,
            employeeOptions,
            () => detailView.close(),
            () => detailView.replace(Detail.Manufacturing(manufacturingOf(context))),
          )
        case Detail.Manufacturing(target) => ManufacturingDetailView(target, () => detailView.close())
      },
    )
  end apply
end PlanningPage
