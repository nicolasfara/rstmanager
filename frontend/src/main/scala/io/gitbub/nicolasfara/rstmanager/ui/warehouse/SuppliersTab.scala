package io.gitbub.nicolasfara.rstmanager.ui.warehouse

import scala.concurrent.ExecutionContext.Implicits.global

import io.github.nicolasfara.rstmanager.api.Dtos.*
import io.github.nicolasfara.rstmanager.api.list.Page
import io.github.nicolasfara.rstmanager.api.list.SupplierList.Columns

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.auth.Role
import io.gitbub.nicolasfara.rstmanager.ui.{ AppBus, Notifications, Pagination, Paging, SubView, TableSort }
import io.gitbub.nicolasfara.rstmanager.ui.Components.*

/**
 * Supplier registry of the warehouse: the suppliers the material MPNs are bought from, searched, sorted and paged by the server. "+ Nuovo fornitore"
 * and "Modifica" (Admin) open the [[SupplierFormView]] page in place of the list (kept mounted, so search, page and sort survive); "Elimina" asks
 * first.
 */
object SuppliersTab:

  /** A loaded page of the suppliers, and whether a search was asked for (an empty page then does not mean "no suppliers yet"). */
  private final case class ShownSuppliers(page: Page[SupplierResponse], filtered: Boolean) derives CanEqual

  private val noSuppliers: Paging.PageSlice[SupplierResponse] = Paging.slice(Nil, 0, Paging.defaultPageSize)

  def apply(): HtmlElement =
    val view = SubView[SupplierFormView.Target]()
    val actionError = Var(Option.empty[ApiError])
    val pendingDelete = Var(Option.empty[SupplierResponse])

    // A supplier referenced by a material is refused with 409 `supplier-in-use`; the error details name the materials.
    def delete(supplier: SupplierResponse): Unit =
      actionError.set(None)
      ApiClient.deleteSupplier(supplier.id).foreach {
        case Right(_) =>
          Notifications.success(s"Fornitore ${supplier.name} eliminato")
          AppBus.mutatedWarehouse()
        case Left(err) => showBannerError(actionError, "Eliminazione fornitore")(err)
      }

    val confirmDeleteModal =
      confirmDialog(
        isOpen = pendingDelete.signal.map(_.isDefined),
        titleText = pendingDelete.signal.map(_.fold("")(s => s"Eliminare il fornitore «${s.name}»?")),
        message = Signal.fromValue("L'operazione non è reversibile. Non è possibile se un materiale di magazzino ne usa gli MPN."),
        confirmLabel = "Elimina",
        tone = DialogTone.Danger,
        onCancel = () => pendingDelete.set(None),
        onConfirm = () => pendingDelete.now().foreach { s => delete(s); pendingDelete.set(None) },
      )

    val query = Var("")
    val pager = Pagination(Paging.defaultPageSize)
    val sort = TableSort.remote(pager)
    val data: Signal[Option[ApiClient.Result[ShownSuppliers]]] =
      pagedLoadable(AppBus.warehouseTicks, pager.query(query.signal, sort.current.signal)) { asked =>
        ApiClient.pageOfSuppliers(asked).map(_.map(ShownSuppliers(_, asked.search.trim.nn.nonEmpty)))
      }

    // The layout on screen: the table from `md` up, the cards below; only that one is built.
    val desktop = isDesktopSignal

    /** True once the supplier being edited was deleted (never for a new one). Asked by id: the list holds one page of the registry. */
    def goneMeanwhile(target: SupplierFormView.Target): Signal[Boolean] = target match
      case SupplierFormView.Target.New => Signal.fromValue(false)
      case SupplierFormView.Target.Edit(supplier) => loadable(AppBus.warehouseTicks)(() => ApiClient.getSupplier(supplier.id)).notFound

    // ---- List: cards below md, table from md ---------------------------------------------------

    def actionButtons(s: SupplierResponse): List[HtmlElement] =
      List(
        button(
          tpe := "button",
          cls := btnSmall,
          aria.label := s"Modifica ${s.name}",
          "Modifica",
          onClick --> (_ => view.open(SupplierFormView.Target.Edit(s))),
        ),
        button(tpe := "button", cls := btnDanger, aria.label := s"Elimina ${s.name}", "Elimina", onClick --> (_ => pendingDelete.set(Some(s)))),
      )

    def contactsCell(s: SupplierResponse): HtmlElement =
      div(
        cls := "min-w-0 wrap-anywhere",
        s.email.map(e => div(e)),
        s.phone.map(p => div(cls := "text-xs", p)),
        Option.when(s.email.isEmpty && s.phone.isEmpty)(div(cls := "text-xs text-slate-400", "—")),
      )

    def renderRow(s: SupplierResponse): HtmlElement =
      tr(
        cls := "border-b border-slate-100 align-top last:border-0",
        td(
          cls := "px-4 py-2 wrap-anywhere",
          div(cls := "font-medium text-slate-800", s.name),
          s.vatNumber.map(vat => div(cls := "text-xs text-slate-500", s"P. IVA $vat")),
          s.notes.map(n => div(cls := "text-xs text-slate-400", n)),
        ),
        td(cls := "px-4 py-2 text-slate-500", contactsCell(s)),
        td(cls := "px-4 py-2 wrap-anywhere text-slate-500", s.address.getOrElse("—")),
        td(cls := "px-4 py-2 text-right", roleGated(Role.Admin)(div(cls := "flex justify-end gap-2", actionButtons(s)))),
      )

    def renderCard(s: SupplierResponse): HtmlElement =
      div(
        cls := "space-y-3 p-4",
        div(
          div(cls := "break-words font-medium text-slate-800", s.name),
          s.vatNumber.map(vat => div(cls := "text-xs text-slate-500", s"P. IVA $vat")),
          s.notes.map(n => div(cls := "break-words text-xs text-slate-400", n)),
        ),
        div(
          cls := "grid grid-cols-2 gap-3 text-sm text-slate-600",
          readField("Contatti", contactsCell(s)),
          readField("Indirizzo", s.address.getOrElse("—")),
        ),
        roleGated(Role.Admin)(div(cls := cardActionsCls, actionButtons(s))),
      )

    def suppliersTable(suppliers: List[SupplierResponse]): HtmlElement =
      div(
        // Mobile: stacked cards. Desktop (md+): the table.
        child <-- desktop.map { onDesktop =>
          if !onDesktop then div(cls := "divide-y divide-slate-100 md:hidden", suppliers.map(renderCard))
          else
            div(
              cls := "hidden overflow-x-auto md:block",
              table(
                cls := "w-full text-sm",
                thead(
                  cls := "border-b border-slate-200 bg-slate-50 text-left text-xs uppercase tracking-wide text-slate-500",
                  tr(
                    sort.header(Columns.supplier, "Fornitore", "px-4 py-2"),
                    sort.header(Columns.contacts, "Contatti", "px-4 py-2"),
                    sort.header(Columns.address, "Indirizzo", "px-4 py-2"),
                    th(cls := "px-4 py-2", span(cls := "sr-only", "Azioni")),
                  ),
                ),
                tbody(suppliers.map(renderRow)),
              ),
            )
        },
      )

    div(
      div(
        cls := "space-y-4",
        view.listMods,
        div(
          cls := "flex justify-end",
          roleGated(Role.Admin)(
            button(
              tpe := "button",
              cls := s"$btnPrimary min-h-10 md:min-h-0",
              "+ Nuovo fornitore",
              onClick --> (_ => view.open(SupplierFormView.Target.New)),
            ),
          ),
        ),
        child.maybe <-- actionError.signal.map(_.map(errorBanner(_, () => actionError.set(None)))),
        card(
          cls := "overflow-hidden",
          div(
            cls := "space-y-2 border-b border-slate-100 p-3",
            searchBox(query, "Cerca per nome, P. IVA, contatti…", pager),
            div(
              cls := "md:hidden",
              sort.picker(List(Columns.supplier -> "Fornitore", Columns.contacts -> "Contatti", Columns.address -> "Indirizzo")),
            ),
          ),
          renderResult(data) { shown =>
            if shown.page.items.nonEmpty then suppliersTable(shown.page.items)
            else if shown.filtered then div(cls := "p-4", emptyState("Nessun fornitore corrisponde alla ricerca."))
            else div(cls := "p-4", emptyState("Nessun fornitore registrato."))
          },
          // Outside the rows, which are rebuilt on every load: the arrow just used keeps the keyboard focus.
          pager.controls(data.loadedOr(noSuppliers)(shown => Paging.of(shown.page))),
        ),
      ),
      view.page(target => SupplierFormView(target, () => view.close(), goneMeanwhile(target))),
      confirmDeleteModal,
    )
  end apply
end SuppliersTab
