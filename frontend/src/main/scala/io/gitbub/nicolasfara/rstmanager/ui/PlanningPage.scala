package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.concurrent.ExecutionContext
import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js.timers.{ clearInterval, setInterval, SetIntervalHandle }

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.Equality.given
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.api.Dtos.*
import io.gitbub.nicolasfara.rstmanager.auth.{ AuthService, Role }
import io.gitbub.nicolasfara.rstmanager.ui.Components.*
import io.gitbub.nicolasfara.rstmanager.ui.ManufacturingDetailView.ManufacturingTarget
import io.gitbub.nicolasfara.rstmanager.ui.PlanningTaskView.TaskTarget
import io.gitbub.nicolasfara.rstmanager.ui.Sorting.Column
import io.gitbub.nicolasfara.rstmanager.ui.employees.CompanyCalendarView

/**
 * Work-planning board: the current plan shown as day columns of task→employee slices, plus a section of completed tasks that can be brought back into
 * planning. This is the focus screen of the app.
 *
 * There is no manual "recalculate" control: the backend recomputes the plan on every order/workforce change, and this page converges on the new plan
 * through the global [[AppBus]] refreshes and a silent poll while it stays mounted.
 */
object PlanningPage:

  /** Interval of the silent background poll that keeps the plan fresh while the page is open. */
  private val pollIntervalMs = 15000

  /** Visual treatment for a planned task slice based on how close its day is to the manufacturing deadline. */
  private[ui] final case class Urgency(cardCls: String, label: String, labelCls: String)

  /**
   * Maps the days between a slice's scheduled day and its manufacturing deadline to a colour scale: red = late, orange = due today, yellow = due
   * tomorrow, sky = due soon, blue = on time.
   */
  private[ui] def urgencyFor(daysToDeadline: Option[Int]): Urgency = daysToDeadline match
    case Some(d) if d < 0 => Urgency("border-rose-300 border-l-rose-500 bg-rose-50", "In ritardo", "bg-rose-100 text-rose-700")
    case Some(0) => Urgency("border-orange-300 border-l-orange-500 bg-orange-50", "Scade oggi", "bg-orange-100 text-orange-700")
    case Some(1) => Urgency("border-amber-300 border-l-amber-500 bg-amber-50", "Scade domani", "bg-amber-100 text-amber-700")
    case Some(d) if d <= 3 => Urgency("border-sky-300 border-l-sky-500 bg-sky-50", s"Tra $d giorni", "bg-sky-100 text-sky-700")
    case Some(_) => Urgency("border-blue-300 border-l-blue-500 bg-blue-50", "In tempo", "bg-blue-100 text-blue-700")
    case None => Urgency("border-slate-200 border-l-slate-300 bg-white", "", "bg-slate-100 text-slate-600")

  /** Groups every slice of the attempt by day, whether the attempt is in progress or completed. */
  private def slicesByDay(state: PlanningStateDto): List[(String, List[ScheduledTaskSliceDto])] =
    state.result match
      case Some(result) => result.schedules.sortBy(_.day).map(schedule => schedule.day -> schedule.slices)
      case None =>
        state.inProgress match
          case Some(inProgress) => inProgress.slices.groupBy(_.day).toList.sortBy(_._1)
          case None => Nil

  private def diagnostics(
      state: PlanningStateDto,
  ): (List[DelayedOrderDto], List[DelayedManufacturingDto], List[UnplannedOrderDto], List[PlanningWarningDto]) =
    state.result
      .map(r => (r.delayedOrders, r.delayedManufacturings, r.unplannedOrders, r.warnings))
      .orElse(state.inProgress.map(ip => (ip.delayedOrders, ip.delayedManufacturings, ip.unplannedOrders, ip.warnings)))
      .getOrElse((Nil, Nil, Nil, Nil))

  /** The page shown in place of the board: one planning task, or a whole manufacturing with its task graph. */
  private enum Detail derives CanEqual:
    case Task(target: TaskTarget)
    case Manufacturing(target: ManufacturingTarget)

  /** The manufacturing page of the task page's manufacturing (same labels, so its header is complete at once). */
  private def manufacturingOf(context: PlanningTaskView.TaskContext): ManufacturingTarget =
    ManufacturingTarget(context.orderId, context.manufacturingId, context.orderNumber, context.manufacturingCode, context.customerName)

  /** A completed scheduled task flattened with its order/manufacturing context, for the completed-tasks section. */
  private final case class CompletedRow(order: OrderResponse, manufacturing: ManufacturingResponse, task: ScheduledTaskDto)

  /** Human context for diagnostics that only carry ids. */
  private final case class ManufacturingContext(order: OrderResponse, manufacturing: ManufacturingResponse)

  /** Completed tasks across all non-cancelled orders, most recently completed first. */
  private def completedRows(orders: List[OrderResponse]): List[CompletedRow] =
    val rows =
      for
        order <- orders if order.status != "cancelled"
        manufacturing <- order.manufacturings
        task <- manufacturing.tasks if task.status == "completed"
      yield CompletedRow(order, manufacturing, task)
    rows.sortBy(_.task.completionDate.getOrElse(""))(using Ordering[String].reverse)

  /** Human phrasing for how much a manufacturing's completion date slips between two ISO instants. */
  private def delayAmount(fromIso: String, toIso: String): String =
    Formats.daysUntil(fromIso, toIso) match
      case Some(1) => "Slitta di 1 giorno"
      case Some(days) if days > 1 => s"Slitta di $days giorni"
      case Some(0) => "Data invariata"
      case Some(days) => s"Anticipa di ${math.abs(days)} giorni"
      case None => "Date da verificare"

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
    val ordersData = loadable(AppBus.ordersTicks)(() => ApiClient.listOrders())
    val employeesData = loadable(AppBus.employeesTicks)(() => ApiClient.listEmployees())
    val customersData = loadable(AppBus.customersTicks)(() => ApiClient.listCustomers())
    val tasksData = loadable(AppBus.tasksTicks)(() => ApiClient.listTasks())
    // Material requirements of the open orders: they change with the orders (demand) and with the warehouse (stock, consumption of completed work).
    val requirementsData =
      loadable(AppBus.ordersTicks.combineWith(AppBus.warehouseTicks))(() => ApiClient.materialRequirements(None))
    val shortagesBySlice: Signal[Map[(UUID, UUID), List[MaterialShortages.SliceShortage]]] = requirementsData.map {
      case Some(Right(response)) => MaterialShortages.bySlice(response)
      case _ => Map.empty
    }
    val closuresList: Signal[List[ClosureResponse]] = loadable(AppBus.calendarTicks)(() => ApiClient.listClosures()).map {
      case Some(Right(list)) => list
      case _ => Nil
    }

    val orderNames: Signal[Map[UUID, String]] = ordersData.map {
      case Some(Right(list)) => list.map(o => o.id -> o.number).toMap
      case _ => Map.empty
    }
    val employeeNames: Signal[Map[UUID, String]] = employeesData.map {
      case Some(Right(list)) => list.map(e => e.id -> s"${e.name} ${e.surname}").toMap
      case _ => Map.empty
    }
    val employeeOptions: Signal[List[(String, String)]] = employeesData.map {
      case Some(Right(list)) => ("" -> "— auto (pianificazione sceglie) —") :: list.map(e => e.id.toString -> s"${e.name} ${e.surname}")
      case _ => List("" -> "—")
    }
    val ordersList: Signal[List[OrderResponse]] = ordersData.map {
      case Some(Right(list)) => list
      case _ => Nil
    }
    val ordersById: Signal[Map[UUID, OrderResponse]] =
      ordersList.map(_.map(order => order.id -> order).toMap)
    // Order id -> "Nome Cognome" of the customer the order belongs to.
    val orderCustomerNames: Signal[Map[UUID, String]] = ordersList.combineWith(customersData).map {
      case (orders, Some(Right(customers))) =>
        val names = customers.map(c => c.id -> s"${c.name} ${c.surname}").toMap
        orders.flatMap(order => names.get(order.customerId).map(order.id -> _)).toMap
      case _ => Map.empty
    }
    val manufacturingContexts: Signal[Map[UUID, ManufacturingContext]] =
      ordersList.map { orders =>
        orders.flatMap(order => order.manufacturings.map(manufacturing => manufacturing.id -> ManufacturingContext(order, manufacturing))).toMap
      }
    // Catalog task id -> task name (from the task catalog).
    val catalogNames: Signal[Map[UUID, String]] = tasksData.map {
      case Some(Right(list)) => list.map(t => t.id -> t.name).toMap
      case _ => Map.empty
    }
    // A slice's `manufacturingId` is a scheduled-manufacturing id; its human label is the manufacturing code.
    val manufacturingCodes: Signal[Map[UUID, String]] =
      ordersList.map(orders => orders.flatMap(_.manufacturings.map(m => m.id -> m.code)).toMap)
    // Target completion date per scheduled manufacturing, used to colour its task slices by urgency.
    val manufacturingDeadlines: Signal[Map[UUID, String]] =
      ordersList.map(orders => orders.flatMap(_.manufacturings.map(m => m.id -> m.completionDate)).toMap)
    // A slice's `taskId` is a scheduled-task instance id; resolve it to the catalog task name.
    val scheduledTaskNames: Signal[Map[UUID, String]] =
      Signal.combine(ordersList, catalogNames).map { case (orders, names) =>
        orders.flatMap(_.manufacturings.flatMap(_.tasks.map(t => t.id -> names.getOrElse(t.taskId, Formats.shortId(t.taskId))))).toMap
      }
    // Resolve a slice's scheduled-task instance id to its current progress/estimate.
    val scheduledTaskById: Signal[Map[UUID, ScheduledTaskDto]] =
      ordersList.map(_.flatMap(_.manufacturings.flatMap(_.tasks.map(t => t.id -> t))).toMap)
    // What the task page needs to describe a task, sampled when it opens (the page keeps that snapshot).
    val taskContextLookup: Signal[
      (Map[UUID, ManufacturingContext], Map[UUID, String], Map[UUID, String], Map[(UUID, UUID), List[MaterialShortages.SliceShortage]]),
    ] =
      Signal.combine(manufacturingContexts, orderCustomerNames, catalogNames, shortagesBySlice)
    def taskContext(
        ctx: ManufacturingContext,
        task: ScheduledTaskDto,
        customers: Map[UUID, String],
        names: Map[UUID, String],
        shortages: Map[(UUID, UUID), List[MaterialShortages.SliceShortage]],
    ): PlanningTaskView.TaskContext =
      PlanningTaskView.TaskContext(
        ctx.order.id,
        ctx.order.number,
        customers.get(ctx.order.id),
        ctx.manufacturing.id,
        ctx.manufacturing.code,
        ctx.manufacturing.description.map(_.trim.nn).filter(_.nonEmpty),
        ctx.manufacturing.completionDate,
        task,
        names.getOrElse(task.taskId, Formats.shortId(task.taskId)),
        ctx.manufacturing.quantity,
        shortages.get((ctx.order.id, ctx.manufacturing.id)).map(MaterialShortages.sliceTitle),
      )

    /** "Riattiva" on a completed task (table row or mobile card): opens its reactivation page. */
    def reactivateButton(row: CompletedRow, extraCls: String): HtmlElement =
      button(
        tpe := "button",
        cls := s"$btnSmall $extraCls",
        "Riattiva",
        onClick.compose(_.sample(taskContextLookup)) --> { case (_, customers, names, shortages) =>
          openTask(TaskTarget.Reactivate(taskContext(ManufacturingContext(row.order, row.manufacturing), row.task, customers, names, shortages)))
        },
      )
    val catalogData = loadable(AppBus.manufacturingsTicks)(() => ApiClient.listManufacturingCatalog())
    val catalogList: Signal[List[ManufacturingCatalogResponse]] = catalogData.map {
      case Some(Right(list)) => list
      case _ => Nil
    }

    // ---- Board filters ---------------------------------------------------------------------------
    val boardFilter = Var(PlanningFilter.empty)
    // Resolves what a slice is filtered on: its employee, its catalog task, its manufacturing template code and the texts the search box matches.
    val sliceKeys: Signal[ScheduledTaskSliceDto => PlanningFilter.Keys] =
      Signal.combine(scheduledTaskById, manufacturingContexts, orderCustomerNames, scheduledTaskNames, employeeNames).map {
        (byId, contexts, customers, taskNames, employees) => slice =>
          val context = contexts.get(slice.manufacturingId)
          PlanningFilter.Keys(
            slice.candidateEmployee.employeeId.toString,
            byId.get(slice.taskId).map(_.taskId.toString).getOrElse(""),
            context.fold("")(_.manufacturing.code),
            context.toList.flatMap(ctx => ctx.order.number :: ctx.manufacturing.code :: ctx.manufacturing.description.toList) ++
              customers.get(slice.orderId) ++ taskNames.get(slice.taskId) ++ employees.get(slice.candidateEmployee.employeeId),
          )
      }
    val catalogTaskLabels: Signal[Map[String, String]] = catalogNames.map(_.map((id, name) => id.toString -> name))
    val employeeLabels: Signal[Map[String, String]] = employeeNames.map(_.map((id, name) => id.toString -> name))
    val manufacturingLabels: Signal[Map[String, String]] = catalogList.map(_.map(entry => entry.code -> s"${entry.code} · ${entry.name}").toMap)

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
      // Urgency (card colour + badge) derived from the slice day vs its manufacturing deadline.
      val urgency: Signal[Urgency] =
        manufacturingDeadlines.map(deadlines =>
          urgencyFor(deadlines.get(slice.manufacturingId).flatMap(deadline => Formats.daysUntil(slice.day, deadline))),
        )
      // The task's overall progress: (completed, expected) hours.
      val progress: Signal[Option[(Int, Int)]] =
        scheduledTaskById.map(_.get(slice.taskId).map(task => (task.completedMinutes.getOrElse(0), task.expectedMinutes)))
      val manufacturingCode: Signal[String] =
        manufacturingCodes.map(_.getOrElse(slice.manufacturingId, Formats.shortId(slice.manufacturingId)))
      val manufacturingDescription: Signal[Option[String]] =
        manufacturingContexts.map(_.get(slice.manufacturingId).flatMap(_.manufacturing.description).map(_.trim.nn).filter(_.nonEmpty))
      val taskName: Signal[String] = scheduledTaskNames.map(_.getOrElse(slice.taskId, Formats.shortId(slice.taskId)))
      val customerName: Signal[Option[String]] = orderCustomerNames.map(_.get(slice.orderId))
      val employeeName: Signal[String] =
        employeeNames.map(_.getOrElse(slice.candidateEmployee.employeeId, Formats.shortId(slice.candidateEmployee.employeeId)))
      val deadlineHint: Signal[String] = manufacturingDeadlines.map(
        _.get(slice.manufacturingId).fold("Consegna lavorazione non disponibile")(d => s"Consegna lavorazione: ${Formats.date(d)}"),
      )
      val shortages: Signal[Option[List[MaterialShortages.SliceShortage]]] = shortagesBySlice.map(_.get((slice.orderId, slice.manufacturingId)))
      val openSlice = Observer[
        (Map[UUID, ManufacturingContext], Map[UUID, String], Map[UUID, String], Map[(UUID, UUID), List[MaterialShortages.SliceShortage]]),
      ] { case (contexts, customers, names, missing) =>
        for
          ctx <- contexts.get(slice.manufacturingId)
          task <- ctx.manufacturing.tasks.find(_.id == slice.taskId)
        do openTask(TaskTarget.Progress(taskContext(ctx, task, customers, names, missing), ctx.manufacturing.preferredEmployeeId, slice.day))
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
            onClick.compose(_.sample(taskContextLookup)) --> openSlice,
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
            child.text <-- orderNames.map(names => s"Ordine ${names.getOrElse(slice.orderId, Formats.shortId(slice.orderId))}"),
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
          onClick.stopPropagation.compose(_.sample(manufacturingContexts, orderCustomerNames)) --> { (contexts, customers) =>
            contexts.get(slice.manufacturingId).foreach { ctx =>
              openManufacturing(
                ManufacturingTarget(ctx.order.id, ctx.manufacturing.id, ctx.order.number, ctx.manufacturing.code, customers.get(ctx.order.id)),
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

    // A company closure day is dimmed and labelled with its reason; the planner leaves it empty (the closure wins over any override).
    def dayColumn(day: String, slices: List[ScheduledTaskSliceDto]): HtmlElement =
      val closure: Signal[Option[ClosureResponse]] = closuresList.map(CompanyCalendarView.closureOn(day, _)).distinct
      div(
        cls := "min-w-0 rounded-md",
        cls <-- closure.map(c => if c.isDefined then "bg-slate-100/70" else "bg-transparent"),
        div(
          cls := "mb-2 flex items-baseline justify-between border-b border-slate-200 pb-1",
          span(cls := "text-sm font-semibold text-slate-700", Formats.date(day)),
          if slices.nonEmpty then span(cls := "text-xs text-slate-400", s"${slices.size}") else emptyNode,
        ),
        child.maybe <-- closure.map(
          _.map(c => div(cls := "px-1 py-2 text-center", badge(s"Chiusura aziendale · ${c.reason}", "bg-slate-200 text-slate-600 border-slate-300"))),
        ),
        if slices.isEmpty then
          div(child.maybe <-- closure.map(c => Option.when(c.isEmpty)(div(cls := "py-4 text-center text-xs text-slate-300", "—"))))
        else div(cls := "space-y-2", slices.map(sliceCard)),
      )

    /**
     * Free-text search plus searchable employee / task / manufacturing selects over the values present in the plan, with a reset and a count of the
     * matching slices.
     */
    def filterBar(slices: List[ScheduledTaskSliceDto], matching: Signal[Int]): HtmlElement =
      val planKeys: Signal[List[PlanningFilter.Keys]] = sliceKeys.map(slices.map)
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
                child.text <-- matching.map(n => s"$n di ${slices.size} task pianificati"),
              ),
              button(tpe := "button", cls := btnGhost, "Azzera filtri", onClick --> (_ => boardFilter.set(PlanningFilter.empty))),
            )
        },
      )
    end filterBar

    def board(state: PlanningStateDto): HtmlElement =
      val days = slicesByDay(state)
      if days.isEmpty then
        emptyState("Nessun task pianificato. La pianificazione si ricalcola automaticamente quando ordini, task o forza lavoro cambiano.")
      else
        // Normalize each day to a YYYY-MM-DD key so that weekKey and weekDays align regardless of the
        // timezone or time component in the backend-produced datetime strings.
        val byDate: List[(String, List[ScheduledTaskSliceDto])] = days.map { case (day, slices) => Formats.dateKey(day) -> slices }
        // Weeks come from the whole plan, so filtering never removes a week from the navigation.
        val weeks: List[String] = byDate.map { case (dk, _) => Formats.weekKey(dk) }.distinct.sorted
        val filteredByDate: Signal[Map[String, List[ScheduledTaskSliceDto]]] =
          boardFilter.signal
            .combineWith(sliceKeys)
            .map { (filter, keysOf) =>
              byDate.map { case (dk, slices) => dk -> slices.filter(slice => filter.matches(keysOf(slice))) }.toMap
            }
            .distinct
        val matching: Signal[Int] = filteredByDate.map(_.values.map(_.size).sum)

        def renderWeekGrid(wk: String, slicesByDate: Map[String, List[ScheduledTaskSliceDto]]): HtmlElement =
          div(
            cls := "grid grid-cols-1 sm:grid-cols-2 md:grid-cols-3 lg:grid-cols-4 xl:grid-cols-5 gap-4",
            Formats.weekDays(wk).map(dk => dayColumn(dk, slicesByDate.getOrElse(dk, Nil))),
          )

        val noMatch: HtmlElement = div(
          cls := "space-y-2",
          emptyState("Nessun task pianificato corrisponde ai filtri o alla ricerca."),
          div(
            cls := "text-center",
            button(tpe := "button", cls := btnGhost, "Azzera filtri", onClick --> (_ => boardFilter.set(PlanningFilter.empty))),
          ),
        )

        div(
          filterBar(byDate.flatMap(_._2), matching),
          child <-- matching.map(_ == 0).distinct.map { empty =>
            if empty then noMatch else weekNavigation(weeks, filteredByDate, renderWeekGrid)
          },
        )
      end if
    end board

    def weekNavigation(
        weeks: List[String],
        filteredByDate: Signal[Map[String, List[ScheduledTaskSliceDto]]],
        renderWeekGrid: (String, Map[String, List[ScheduledTaskSliceDto]]) => HtmlElement,
    ): HtmlElement =
      if weeks.size <= 1 then div(child <-- filteredByDate.map(renderWeekGrid(weeks.head, _)))
      else
        val totalWeeks = weeks.size
        val clampedIdx: Signal[Int] = weekIndex.signal.map(i => math.min(i, totalWeeks - 1))
        val weekRangeLabel: Signal[String] = clampedIdx.map { i =>
          val wd = Formats.weekDays(weeks(i))
          s"${Formats.date(wd.head)} – ${Formats.date(wd.last)}"
        }
        div(
          cls := "space-y-3",
          div(
            cls := "flex items-center justify-between gap-4",
            button(
              tpe := "button",
              cls := s"$btnSmall disabled:opacity-40 disabled:cursor-not-allowed",
              "← Settimana prec.",
              disabled <-- clampedIdx.map(_ <= 0),
              onClick --> (_ => weekIndex.update(i => math.max(0, i - 1))),
            ),
            div(
              cls := "flex flex-col items-center gap-0.5",
              span(cls := "text-sm font-semibold text-slate-700", child.text <-- weekRangeLabel),
              span(
                cls := "text-xs text-slate-400",
                child.text <-- clampedIdx.map(i => s"Settimana ${i + 1} di $totalWeeks"),
              ),
            ),
            button(
              tpe := "button",
              cls := s"$btnSmall disabled:opacity-40 disabled:cursor-not-allowed",
              "Settimana succ. →",
              disabled <-- clampedIdx.map(_ >= totalWeeks - 1),
              onClick --> (_ => weekIndex.update(i => math.min(totalWeeks - 1, i + 1))),
            ),
          ),
          child <-- clampedIdx.combineWith(filteredByDate).map((i, slicesByDate) => renderWeekGrid(weeks(i), slicesByDate)),
        )
      end if
    end weekNavigation

    // ---- Completed tasks -------------------------------------------------------------------------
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
              // Mobile: card per ogni riga
              div(cls := "sm:hidden", rows.map(completedCard)),
              // Desktop: tabella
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
              ),
            )
          },
      )
    end completedSection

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

    // Delays of the current plan, grouped by order (see [[PlanningDelays]]); outside `renderResult`, so the search keeps its focus across reloads.
    val delayGroups: Signal[List[PlanningDelays.DelayGroup]] =
      planningData.map {
        case Some(Right(state)) =>
          val (orderDelays, manufacturingDelays, _, _) = diagnostics(state)
          (orderDelays, manufacturingDelays)
        case _ => (Nil, Nil)
      }
        .combineWith(ordersById)
        .map((orderDelays, manufacturingDelays, orders) => PlanningDelays.groups(orderDelays, manufacturingDelays, orders))
        .distinct
    val delayQuery = Var("")
    val delayPager = Pagination(Paging.pageSizes.min)
    val delaySearchFields: Signal[PlanningDelays.DelayGroup => List[String]] =
      orderCustomerNames.map(names => group => ListSearch.delayGroup(group, names.get(group.orderId)))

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

    def panel(title: String, items: List[String], tone: String): com.raquo.laminar.nodes.ChildNode.Base =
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
        child <-- requirementsData.map {
          case Some(Right(response)) =>
            panel(
              "Materiali da ordinare",
              MaterialShortages.toOrder(response).map(MaterialShortages.toOrderText) ++ MaterialShortages.unknownTexts(response),
              "text-amber-700",
            )
          case _ => emptyNode
        },
      )

    // ---- Order simulator ---------------------------------------------------------------------------
    // Estimates the first feasible completion date for a hypothetical order (by total hours or by catalog
    // manufacturings) without persisting anything: existing commitments keep their capacity.
    val simOpen = Var(false)
    val simMode = Var("hours")
    val simHours = Var("")
    // Ordered selection of catalog manufacturing ids; the same template may appear multiple times.
    val simSelected = Var(List.empty[UUID])
    val simRunning = Var(false)
    val simResult = Var(Option.empty[ApiClient.Result[OrderSimulationResponse]])
    // Selection grouped per template with its occurrence count, for the selected-items list.
    val simRows: Signal[List[(ManufacturingCatalogResponse, Int)]] =
      catalogList.combineWith(simSelected.signal).map { case (catalog, selected) =>
        val byId = catalog.map(entry => entry.id -> entry).toMap
        selected.groupBy(identity).toList.flatMap { case (id, occurrences) => byId.get(id).map(_ -> occurrences.size) }.sortBy(_._1.name)
      }
    // Client-side preview of the selected templates' default hours (the backend recomputes them authoritatively).
    val simSelectedMinutes: Signal[Int] = simRows.map(_.map((entry, count) => entry.totalRequiredMinutes * count).sum)

    def simAdd(id: UUID): Unit =
      simSelected.update(_ :+ id)
      simResult.set(None)

    /** Removes one occurrence of the template from the selection. */
    def simRemoveOne(id: UUID): Unit =
      simSelected.update { selected =>
        val index = selected.indexOf(id)
        if index < 0 then selected else selected.patch(index, Nil, 1)
      }
      simResult.set(None)

    /** Removes every occurrence of the template from the selection. */
    def simRemoveAll(id: UUID): Unit =
      simSelected.update(_.filterNot(_.equals(id)))
      simResult.set(None)

    def runSimulation(): Unit =
      def invalid(message: String): Unit = simResult.set(Some(Left(ApiError("invalid", message, Nil))))
      val request = simMode.now() match
        case "hours" =>
          Formats.parseDuration(simHours.now()) match
            case Some(minutes) if minutes >= 1 => Some(OrderSimulationRequest(Some(minutes), None))
            case _ =>
              invalid("Inserisci una durata valida nel formato h:mm (es. 40:00).")
              None
        case _ =>
          val ids = simSelected.now().toList
          if ids.isEmpty then
            invalid("Seleziona almeno una lavorazione.")
            None
          else Some(OrderSimulationRequest(None, Some(ids)))
      request.foreach { req =>
        simRunning.set(true)
        simResult.set(None)
        ApiClient.simulateOrder(req).foreach { result =>
          simRunning.set(false)
          simResult.set(Some(result))
        }
      }
    end runSimulation

    def simModeButton(mode: String, labelText: String): HtmlElement =
      button(
        tpe := "button",
        cls := "rounded-md px-3 py-1.5 text-sm font-medium transition",
        cls <-- simMode.signal.map(current =>
          if current == mode then "bg-slate-900 text-white" else "border border-slate-300 text-slate-600 hover:bg-slate-100",
        ),
        labelText,
        onClick --> { _ =>
          simMode.set(mode)
          simResult.set(None)
        },
      )

    /**
     * Search box over the manufacturing catalog: typing filters by code, name or description (term by term, see [[SearchTerms]]), clicking a match
     * appends one occurrence to the selection. The dropdown stays open after an add (the click keeps the input focused), so the same template can be
     * added multiple times in a row.
     */
    def simCatalogPicker(catalog: List[ManufacturingCatalogResponse]): HtmlElement =
      val maxResults = 8
      val query = Var("")
      val open = Var(false)
      val filtered: Signal[(List[ManufacturingCatalogResponse], Int)] = query.signal.map { typed =>
        val matches = catalog.filter(entry => SearchTerms.matchesAny(typed, List(entry.code, entry.name) ++ entry.description.toList))
        (matches.take(maxResults), (matches.size - maxResults).max(0))
      }
      div(
        cls := "relative max-w-md",
        input(
          typ := "text",
          cls := "w-full rounded-md border border-slate-300 px-2.5 py-1.5 text-sm text-slate-800 focus:border-slate-500 focus:outline-none focus:ring-1 focus:ring-slate-500",
          placeholder := "Cerca una lavorazione per nome o codice…",
          controlled(value <-- query.signal, onInput.mapToValue --> { text => query.set(text); open.set(true) }),
          onFocus --> { _ => open.set(true) },
          // Adds happen on the options' mousedown, which fires before this blur.
          onBlur --> { _ => open.set(false) },
          onKeyDown.filter(_.key == "Escape") --> { _ => open.set(false) },
        ),
        child <-- open.signal.combineWith(filtered).map { case (isOpen, options, hiddenCount) =>
          if !isOpen then emptyNode
          else
            div(
              cls := "absolute z-30 mt-1 max-h-56 w-full overflow-y-auto rounded-md border border-slate-200 bg-white shadow-lg",
              if options.isEmpty then div(cls := "px-2.5 py-2 text-sm text-slate-400", "Nessun risultato")
              else
                options.map { entry =>
                  div(
                    cls := "flex cursor-pointer items-center justify-between gap-2 px-2.5 py-1.5 hover:bg-slate-100",
                    div(
                      cls := "min-w-0",
                      div(cls := "truncate text-sm text-slate-700", entry.name),
                      div(cls := "truncate text-xs text-slate-400", entry.code),
                    ),
                    span(cls := "shrink-0 text-xs tabular-nums text-slate-500", s"${Formats.duration(entry.totalRequiredMinutes)}h"),
                    // `mousedown` (not `click`) so it wins over the input's blur; preventDefault keeps the input focused.
                    onMouseDown.preventDefault --> { _ => simAdd(entry.id) },
                  )
                }
              ,
              if hiddenCount > 0 then
                div(
                  cls := "border-t border-slate-100 px-2.5 py-1.5 text-xs text-slate-400",
                  s"… e altri $hiddenCount risultati — continua a digitare per affinare la ricerca",
                )
              else emptyNode,
            )
        },
      )
    end simCatalogPicker

    /** One selected template with its occurrence count: − removes one occurrence, + adds one, ✕ removes them all. */
    def simSelectedRow(entry: ManufacturingCatalogResponse, count: Int): HtmlElement =
      div(
        cls := "flex items-center justify-between gap-2 rounded-md border border-slate-200 bg-slate-50 px-2.5 py-1.5",
        div(
          cls := "min-w-0",
          div(
            cls := "flex items-baseline gap-1.5",
            span(cls := "truncate text-sm font-medium text-slate-800", entry.name),
            if count > 1 then span(cls := "shrink-0 rounded bg-slate-200 px-1.5 text-xs font-semibold tabular-nums text-slate-700", s"×$count")
            else emptyNode,
          ),
          div(cls := "truncate text-xs text-slate-400", s"${entry.code} · ${Formats.duration(entry.totalRequiredMinutes)}h cad."),
        ),
        div(
          cls := "flex shrink-0 items-center gap-1",
          button(
            tpe := "button",
            cls := btnSmall,
            aria.label := "Togli un'occorrenza",
            title := "Togli un'occorrenza",
            "−",
            onClick --> (_ => simRemoveOne(entry.id)),
          ),
          button(
            tpe := "button",
            cls := btnSmall,
            aria.label := "Aggiungi un'occorrenza",
            title := "Aggiungi un'occorrenza",
            "+",
            onClick --> (_ => simAdd(entry.id)),
          ),
          button(
            tpe := "button",
            cls := btnDanger,
            aria.label := "Rimuovi dalla simulazione",
            title := "Rimuovi dalla simulazione",
            "✕",
            onClick --> (_ => simRemoveAll(entry.id)),
          ),
        ),
      )

    def simResultBanner(response: OrderSimulationResponse): HtmlElement =
      if response.feasible then
        div(
          cls := "rounded-md border border-emerald-200 bg-emerald-50 p-3",
          div(
            cls := "flex flex-wrap items-baseline gap-x-2 gap-y-1",
            span(cls := "text-sm font-semibold text-emerald-800", "Prima data utile:"),
            span(
              cls := "text-base font-bold tabular-nums text-emerald-900",
              response.estimatedCompletionDate.map(Formats.date).getOrElse("—"),
            ),
          ),
          div(
            cls := "mt-1 flex flex-wrap gap-x-4 gap-y-0.5 text-xs text-emerald-700",
            response.startDate.map(start => span(s"Inizio lavori: ${Formats.date(start)}")).getOrElse(emptyNode),
            span(s"Ore da pianificare: ${Formats.duration(response.totalMinutes)}h"),
          ),
          p(
            cls := "mt-1.5 text-xs text-emerald-600",
            "Stima calcolata con la capacità residua: gli ordini già pianificati mantengono le loro assegnazioni.",
          ),
        )
      else
        div(
          cls := "rounded-md border border-rose-200 bg-rose-50 p-3",
          div(cls := "text-sm font-semibold text-rose-800", "Non pianificabile con la forza lavoro attuale"),
          if response.reasons.nonEmpty then ul(cls := "mt-1 list-disc pl-5 text-xs text-rose-700", response.reasons.map(reason => li(reason.message)))
          else emptyNode,
        )

    val simulatorSection: HtmlElement =
      card(
        div(
          cls := "flex cursor-pointer items-center justify-between px-4 py-3",
          cls <-- simOpen.signal.map(open => if open then "border-b border-slate-100" else ""),
          onClick --> (_ => simOpen.update(!_)),
          div(
            div(cls := "text-sm font-semibold text-slate-800", "Simulatore ordine"),
            div(
              cls := "text-xs text-slate-400",
              "Stima la prima data utile di consegna per un nuovo ordine, senza modificare la pianificazione.",
            ),
          ),
          span(cls := "text-slate-400", child.text <-- simOpen.signal.map(open => if open then "▲" else "▼")),
        ),
        child <-- simOpen.signal.map { open =>
          if !open then emptyNode
          else
            div(
              cls := "space-y-3 p-4",
              div(cls := "flex gap-2", simModeButton("hours", "Ore totali"), simModeButton("manufacturings", "Lavorazioni dal catalogo")),
              child <-- simMode.signal.map {
                case "hours" =>
                  div(
                    cls := "max-w-xs",
                    field("Ore complessive stimate (h:mm)", textInput(simHours, "es. 40:00")),
                  )
                case _ =>
                  div(
                    child <-- catalogData.map {
                      case None => spinner
                      case Some(Left(err)) => errorBanner(err)
                      case Some(Right(Nil)) => emptyState("Nessuna lavorazione a catalogo.")
                      case Some(Right(catalog)) =>
                        div(
                          cls := "space-y-2",
                          simCatalogPicker(catalog.sortBy(_.name)),
                          child <-- simRows.map { rows =>
                            if rows.isEmpty then
                              div(cls := "text-xs text-slate-400", "Nessuna lavorazione selezionata: cerca e clicca per aggiungerla.")
                            else
                              div(
                                cls := "grid grid-cols-1 gap-2 sm:grid-cols-2 lg:grid-cols-3",
                                rows.map((entry, count) => simSelectedRow(entry, count)),
                              )
                          },
                          div(
                            cls := "text-xs text-slate-500",
                            child.text <-- simSelected.signal.combineWith(simSelectedMinutes).map { case (selected, minutes) =>
                              if selected.isEmpty then ""
                              else s"${selected.size} lavorazioni selezionate · ${Formats.duration(minutes)}h stimate da catalogo"
                            },
                          ),
                        )
                    },
                  )
              },
              div(
                button(
                  tpe := "button",
                  cls := btnPrimary,
                  disabled <-- simRunning.signal,
                  child.text <-- simRunning.signal.map(running => if running then "Simulazione…" else "Simula"),
                  onClick --> (_ => runSimulation()),
                ),
              ),
              child <-- simResult.signal.map {
                case None => emptyNode
                case Some(Left(err)) => errorBanner(err)
                case Some(Right(response)) => simResultBanner(response)
              },
            )
        },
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
        simulatorSection,
        delaysSection,
        renderResult(planningData) { state =>
          div(
            cls := "space-y-4",
            panel("Errori di dominio", state.errors.map(e => e.message), "text-rose-600"),
            card(
              div(
                cls := "border-b border-slate-100 px-4 py-3",
                div(cls := "text-sm font-semibold text-slate-800", "Pianificazione attuale"),
                roleGated(Role.Operator)(
                  div(cls := "text-xs text-slate-400", "Clicca un task per aggiornare ore svolte e ore totali, o per segnarlo completato."),
                ),
              ),
              div(cls := "p-4", board(state)),
            ),
            diagnosticsSection(state),
          )
        },
        child <-- ordersList.map(completedSection),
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
