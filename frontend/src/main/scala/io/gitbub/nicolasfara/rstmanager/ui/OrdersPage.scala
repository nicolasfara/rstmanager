package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global

import io.github.nicolasfara.rstmanager.api.Dtos.*
import io.github.nicolasfara.rstmanager.api.list.OrderList.Columns
import io.github.nicolasfara.rstmanager.api.list.Page

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.Equality.given
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.auth.{ AuthService, Role }
import io.gitbub.nicolasfara.rstmanager.ui.Components.*

/**
 * Orders: filterable list with lifecycle transitions. "+ Nuovo ordine", "Duplica", "Modifica" and "Dettagli" open the order form page
 * ([[OrderFormView]]) in place of the list, which stays mounted but hidden ([[SubView]]), so its filters, search, page and scroll survive. Completing
 * or delivering an order asks for an explicit acknowledgement first. Each order expands inline into a summary of its manufacturings and tasks
 * ([[OrderSummaryPanel]]).
 */
object OrdersPage:

  /** Status filter chips: filter value -> label. An empty value means "all". */
  private val statusFilters = List(
    "" -> "Tutti",
    "in_progress" -> "In corso",
    "suspended" -> "Sospesi",
    "completed" -> "Completati",
    "delivered" -> "Consegnati",
    "cancelled" -> "Annullati",
  )

  private val chipBase = "rounded-full px-3 py-1 text-xs font-medium border transition-colors"
  private def chipCls(active: Boolean): String =
    if active then s"$chipBase bg-slate-900 text-white border-slate-900"
    else s"$chipBase bg-white text-slate-600 border-slate-300 hover:bg-slate-100"

  /** The columns of the orders table (chevron, order, customer, status, priority, delivery, manufacturings, actions): the span of a summary row. */
  private val tableColumns = 8

  /** The banner of a refused lifecycle action, over the list. */
  private val listErrorId = "order-list-error"

  /** A loaded page of the orders, and whether a search or a status filter was asked for (an empty page then does not mean "no orders yet"). */
  private final case class ShownOrders(page: Page[OrderResponse], filtered: Boolean) derives CanEqual

  private val noOrders: Paging.PageSlice[OrderResponse] = Paging.slice(Nil, 0, Paging.defaultPageSize)

  /** A lifecycle transition awaiting an explicit user acknowledgement. */
  private final case class ConfirmData(orderId: UUID, action: String, title: String, message: String)

  def apply(): HtmlElement =
    val pageError = Var(Option.empty[ApiError])
    val view = SubView[OrderTarget]()
    val statusFilter = Var("")
    val query = Var("")
    val pager = Pagination(Paging.defaultPageSize)
    val sort = TableSort.remote(pager)
    // Searched, filtered, sorted and cut by the server, which also reads the customer names: a renamed customer reloads the page too.
    val ordersData: Signal[Option[ApiClient.Result[ShownOrders]]] =
      pagedLoadable(AppBus.ordersTicks.combineWith(AppBus.customersTicks), pager.query(query.signal, sort.current.signal).combineWith(statusFilter)) {
        (asked, status) =>
          val filtered = status.nonEmpty || asked.search.trim.nn.nonEmpty
          ApiClient.pageOfOrders(asked, Option.when(status.nonEmpty)(status)).map(_.map(ShownOrders(_, filtered)))
      }
    val customersData = loadable(AppBus.customersTicks)(() => ApiClient.listCustomers())
    val tasksData = loadable(AppBus.tasksTicks)(() => ApiClient.listTasks())
    val manufacturingCatalogData = loadable(AppBus.manufacturingsTicks)(() => ApiClient.listManufacturingCatalog())
    val employeesData = loadable(AppBus.employeesTicks)(() => ApiClient.listEmployees())
    val manufacturingCatalogs = Var(List.empty[ManufacturingCatalogResponse])
    val taskCatalog = Var(List.empty[TaskResponse])
    // Ids of the orders whose summary is open (several at once).
    val expanded = Var(Set.empty[String])

    val customersMap: Signal[Map[UUID, String]] = customersData.loadedOr(Map.empty[UUID, String])(_.map(c => c.id -> Names.customer(c)).toMap)
    val customerOptions: Signal[List[(String, String)]] =
      customersData.loadedOr(List.empty[(String, String)])(_.map(c => c.id.toString -> Names.customer(c)))
    val employeeOptions: Signal[List[(String, String)]] =
      employeesData.loadedOr(List("" -> "—"))(Names.employeeOptions(_, "— auto (pianificazione sceglie) —"))

    // The form pages get the shared loaded data; each opening mounts a fresh page, so it starts from a fresh draft.
    val formDeps = OrderFormView.Deps(
      customerOptions,
      taskCatalog.signal,
      manufacturingCatalogs.signal,
      employeeOptions,
    )

    // The names the inline summaries show, from the catalogs already loaded.
    val summaryLookups: Signal[OrderSummaryPanel.Lookups] =
      tasksData
        .loadedOr(Map.empty[UUID, String])(_.map(t => t.id -> t.name).toMap)
        .combineWith(manufacturingCatalogs.signal, employeesData.loadedOr(Map.empty[UUID, String])(_.map(e => e.id -> Names.employee(e)).toMap))
        .map((tasks, catalogs, employees) => OrderSummaryPanel.Lookups(tasks, catalogs.map(c => c.code -> c.name).toMap, employees))

    // ---- Row actions -----------------------------------------------------------------------------
    val confirm = Var(Option.empty[ConfirmData])

    /**
     * The outcome of a lifecycle request: a success refreshes the orders and clears a previous refusal; a refusal shows in a dismissible banner over
     * the list (the only feedback: no toast) and gets the focus.
     */
    def settle(context: String)(result: ApiClient.Result[?]): Unit = result match
      case Right(_) =>
        pageError.set(None)
        AppBus.mutatedOrders()
      case Left(err) =>
        showBannerError(pageError, context)(err)
        FormFocus.focus(listErrorId)

    def transition(id: UUID, action: String): Unit =
      ApiClient.orderTransition(id, TransitionRequest(action, None)).foreach(settle("Transizione ordine"))

    def cancelOrder(id: UUID): Unit =
      ApiClient.deleteOrder(id, None).foreach(settle("Annullamento ordine"))

    /** Completing/delivering/cancelling changes the order lifecycle, so it goes through an acknowledgement dialog first. */
    def requestTransition(order: OrderResponse, action: String): Unit =
      OrderStatus.confirmation(action, order.number) match
        case Some((title, message)) => confirm.set(Some(ConfirmData(order.id, action, title, message)))
        case None => transition(order.id, action)

    /** Runs an acknowledged action: cancellation goes through the delete endpoint, everything else is a lifecycle transition. */
    def runConfirmed(data: ConfirmData): Unit =
      if data.action == "cancel" then cancelOrder(data.orderId) else transition(data.orderId, data.action)

    def transitionButtons(order: OrderResponse): List[HtmlElement] =
      OrderStatus.transitions(order.status).map { case (action, label) =>
        button(tpe := "button", cls := btnSmall, label, onClick --> (_ => requestTransition(order, action)))
      }

    // ---- Confirmation (ACK) dialog ---------------------------------------------------------------
    val ackDialog =
      confirmDialog(
        isOpen = confirm.signal.map(_.isDefined),
        titleText = confirm.signal.map(_.fold("")(_.title)),
        message = confirm.signal.map(_.fold("")(_.message)),
        confirmLabel = "Conferma",
        tone = DialogTone.Neutral,
        onCancel = () => confirm.set(None),
        onConfirm = () => confirm.now().foreach { c => runConfirmed(c); confirm.set(None) },
      )

    // ---- Row / table rendering -------------------------------------------------------------------
    def openLabel(order: OrderResponse): String =
      if OrderStatus.isEditable(order.status) && AuthService.currentHasRole(Role.Operator) then "Modifica" else "Dettagli"

    def orderActionButtons(order: OrderResponse): List[HtmlElement] =
      val canOperate = AuthService.currentHasRole(Role.Operator)
      val detailsButton = button(
        tpe := "button",
        cls := btnSmall,
        openLabel(order),
        onClick --> (_ => view.open(OrderFormView.targetFor(order))),
      )
      // Any order can be copied, closed ones included: the copy is a new order, created only on submit.
      val duplicateButton =
        button(tpe := "button", cls := btnSmall, "Duplica", onClick --> (_ => view.open(OrderTarget.Duplicate(order))))
      // Cancelling removes the order (DELETE), which the server restricts to admins.
      val cancelButton =
        if order.status == "cancelled" || !AuthService.currentHasRole(Role.Admin) then Nil
        else List(button(tpe := "button", cls := btnDanger, "Annulla ordine", onClick --> (_ => requestTransition(order, "cancel"))))
      detailsButton :: (if canOperate then duplicateButton :: transitionButtons(order) else Nil) ++ cancelButton

    // ---- Inline summary ----------------------------------------------------------------------------
    def isOpen(order: OrderResponse): Signal[Boolean] = expanded.signal.map(_.contains(order.id.toString)).distinct

    def toggle(order: OrderResponse): Unit =
      val id = order.id.toString
      expanded.update(open => if open.contains(id) then open - id else open + id)

    def chevron(open: Signal[Boolean]): HtmlElement =
      span(
        aria.hidden := true,
        cls := "inline-block shrink-0 text-xs text-slate-400 transition-transform",
        cls <-- open.map(isOpen => if isOpen then "rotate-90" else ""),
        "▶",
      )

    def summaryPanel(order: OrderResponse): HtmlElement =
      OrderSummaryPanel(order, summaryLookups, DayText.today(), openLabel(order), () => view.open(OrderFormView.targetFor(order)))

    // The layout on screen: the table from `md` up, the cards below.
    val desktop = isDesktopSignal

    /**
     * Renders the summary only while open and only in the layout on screen (`forDesktop`: the table row, else the card), so it is mounted once and a
     * closed one costs nothing on a long page.
     */
    def lazySummary(order: OrderResponse, open: Signal[Boolean], forDesktop: Boolean): Modifier[HtmlElement] =
      child.maybe <-- open.combineWith(desktop).map((isOpen, onDesktop) => Option.when(isOpen && onDesktop == forDesktop)(summaryPanel(order)))

    def renderOrderCard(order: OrderResponse): HtmlElement =
      val taskCount = order.manufacturings.map(_.tasks.size).sum
      val open = isOpen(order)
      val panelId = s"order-summary-card-${order.id}"
      div(
        cls := "space-y-3 p-4",
        div(
          cls := "flex items-start justify-between gap-3",
          div(
            cls := "min-w-0",
            div(cls := "break-words font-medium text-slate-800", order.number),
            div(
              cls := "mt-1 text-sm text-slate-600",
              child.text <-- customersMap.map(_.getOrElse(order.customerId, Formats.shortId(order.customerId))),
            ),
            order.description.map(d => div(cls := "mt-1 break-words text-xs text-slate-400", d)).getOrElse(emptyNode),
          ),
          div(cls := "shrink-0", statusBadge(order.status)),
        ),
        div(
          cls := "grid grid-cols-2 gap-3 text-sm",
          readField("Priorità", OrderFormView.priorityBadge(order.priority)),
          readField("Consegna", Formats.date(order.deliveryDate)),
          readField("Lavorazioni", s"${order.manufacturings.size} lav."),
          readField("Task", s"$taskCount task"),
        ),
        div(
          cls := cardActionsCls,
          orderActionButtons(order),
        ),
        div(
          cls := "border-t border-slate-100 pt-2",
          button(
            tpe := "button",
            cls := "flex min-h-10 w-full items-center gap-2 rounded-md text-left text-sm font-medium text-slate-600 hover:text-slate-900 focus:outline-none focus-visible:ring-2 focus-visible:ring-slate-500",
            aria.expanded <-- open,
            aria.controls := panelId,
            chevron(open),
            "Riepilogo lavorazioni",
            onClick.stopPropagation --> (_ => toggle(order)),
          ),
          div(
            idAttr := panelId,
            cls := "-mx-4 mt-2 border-y border-slate-200",
            cls <-- open.map(isOpen => if isOpen then "" else "hidden"),
            lazySummary(order, open, false),
          ),
        ),
      )
    end renderOrderCard

    /** One order of the table: its row, then (always present, hidden while closed) the row of its summary, grouped in their own `tbody`. */
    def renderRow(order: OrderResponse): HtmlElement =
      val taskCount = order.manufacturings.map(_.tasks.size).sum
      val open = isOpen(order)
      val panelId = s"order-summary-row-${order.id}"
      tbody(
        cls := "border-b border-slate-100 last:border-0",
        tr(
          cls := "align-top",
          td(
            cls := "w-12 py-1 pl-2 pr-0",
            button(
              tpe := "button",
              cls := "inline-flex h-10 w-10 items-center justify-center rounded-md hover:bg-slate-100 focus:outline-none focus-visible:ring-2 focus-visible:ring-slate-500",
              aria.expanded <-- open,
              aria.controls := panelId,
              aria.label := s"Mostra riepilogo ordine ${order.number}",
              title := "Riepilogo lavorazioni",
              chevron(open),
              onClick.stopPropagation --> (_ => toggle(order)),
            ),
          ),
          // The order cell toggles the summary too (a wider target than the chevron, which stays the keyboard control).
          td(
            cls := "cursor-pointer px-4 py-2",
            title := "Mostra o nascondi il riepilogo delle lavorazioni",
            onClick --> (_ => toggle(order)),
            div(cls := "font-medium text-slate-800", order.number),
            order.description.map(d => div(cls := "text-xs text-slate-400", d)).getOrElse(emptyNode),
          ),
          td(cls := "px-4 py-2 text-slate-600", child.text <-- customersMap.map(_.getOrElse(order.customerId, Formats.shortId(order.customerId)))),
          td(cls := "px-4 py-2", statusBadge(order.status)),
          td(cls := "px-4 py-2", OrderFormView.priorityBadge(order.priority)),
          td(cls := "px-4 py-2 text-slate-500", Formats.date(order.deliveryDate)),
          td(cls := "px-4 py-2 text-slate-500", s"${order.manufacturings.size} lav. · $taskCount task"),
          td(
            cls := "px-4 py-2",
            div(
              cls := "flex flex-wrap justify-end gap-2",
              orderActionButtons(order),
            ),
          ),
        ),
        tr(
          idAttr := panelId,
          cls <-- open.map(isOpen => if isOpen then "" else "hidden"),
          // Pinned to the visible width of the scrolling table (`100cqw` of its `@container`), so it never scrolls out sideways.
          td(colSpan := tableColumns, cls := "border-t border-slate-200 p-0", div(cls := "sticky left-0 w-[100cqw]", lazySummary(order, open, true))),
        ),
      )
    end renderRow

    val filterBar =
      div(
        cls := "mb-4 flex flex-wrap items-center gap-2",
        statusFilters.map { case (value, labelText) =>
          button(
            tpe := "button",
            cls <-- statusFilter.signal.map(current => chipCls(current == value)),
            labelText,
            onClick --> { _ => statusFilter.set(value); pager.reset() },
          )
        },
        div(cls := "w-full sm:ml-auto sm:w-80", searchBox(query, "Cerca per numero, cliente, lavorazione…", pager)),
        div(
          cls := "w-full md:hidden",
          sort.picker(
            List(
              Columns.number -> "Ordine",
              Columns.customer -> "Cliente",
              Columns.status -> "Stato",
              Columns.priority -> "Priorità",
              Columns.delivery -> "Consegna",
              Columns.manufacturings -> "Lavorazioni",
            ),
          ),
        ),
      )

    def ordersTable(visible: List[OrderResponse]): HtmlElement =
      val visibleIds = visible.map(_.id.toString).toSet
      val allOpen = expanded.signal.map(open => visibleIds.subsetOf(open)).distinct
      div(
        div(
          cls := "flex justify-end border-b border-slate-100 px-4 py-2",
          button(
            tpe := "button",
            cls := s"$btnSmall min-h-10 md:min-h-0",
            child.text <-- allOpen.map(all => if all then "Comprimi tutto" else "Espandi tutto"),
            onClick --> (_ => expanded.update(open => if visibleIds.subsetOf(open) then open -- visibleIds else open ++ visibleIds)),
          ),
        ),
        // Only the layout on screen is built: the cards below `md`, the table from `md` up.
        child <-- desktop.map { onDesktop =>
          if !onDesktop then div(cls := "divide-y divide-slate-100 md:hidden", visible.map(renderOrderCard))
          else
            div(
              cls := "@container hidden overflow-x-auto md:block",
              table(
                cls := "w-full text-sm",
                thead(
                  cls := "border-b border-slate-200 bg-slate-50 text-left text-xs uppercase tracking-wide text-slate-500",
                  tr(
                    th(cls := "w-12 py-2 pl-2 pr-0", span(cls := "sr-only", "Riepilogo")),
                    sort.header(Columns.number, "Ordine", "px-4 py-2"),
                    sort.header(Columns.customer, "Cliente", "px-4 py-2"),
                    sort.header(Columns.status, "Stato", "px-4 py-2"),
                    sort.header(Columns.priority, "Priorità", "px-4 py-2"),
                    sort.header(Columns.delivery, "Consegna", "px-4 py-2"),
                    sort.header(Columns.manufacturings, "Lavorazioni", "px-4 py-2"),
                    th(cls := "px-4 py-2"),
                  ),
                ),
                visible.map(renderRow),
              ),
            )
        },
      )
    end ordersTable

    // ---- Page layout -----------------------------------------------------------------------------
    div(
      manufacturingCatalogData --> {
        case Some(Right(list)) => manufacturingCatalogs.set(list)
        case _ => ()
      },
      tasksData --> {
        case Some(Right(list)) => taskCatalog.set(list)
        case _ => ()
      },
      div(
        view.listMods,
        div(
          cls := "mb-4 flex items-center justify-between",
          sectionTitle("Ordini"),
          roleGated(Role.Operator)(
            button(
              tpe := "button",
              cls := btnPrimary,
              "+ Nuovo ordine",
              onClick --> (_ => view.open(OrderTarget.Create)),
            ),
          ),
        ),
        RegistryPage.listError(pageError, listErrorId),
        filterBar,
        card(
          cls := "overflow-hidden",
          renderResult(ordersData) { shown =>
            if shown.page.items.nonEmpty then ordersTable(shown.page.items)
            else if shown.filtered then div(cls := "p-4", emptyState("Nessun ordine corrisponde ai filtri."))
            else div(cls := "p-4", emptyState("Nessun ordine. Crea il primo ordine."))
          },
          // Outside the rows, which are rebuilt on every load: the arrow just used keeps the keyboard focus.
          pager.controls(ordersData.loadedOr(noOrders)(shown => Paging.of(shown.page))),
        ),
      ),
      view.page(target => OrderFormView(formDeps, target, () => view.close())),
      ackDialog,
    )
  end apply
end OrdersPage
