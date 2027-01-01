package io.gitbub.nicolasfara.rstmanager.ui.warehouse

import scala.concurrent.ExecutionContext.Implicits.global

import io.github.nicolasfara.rstmanager.api.Dtos.*
import io.github.nicolasfara.rstmanager.api.list.MaterialList.Columns
import io.github.nicolasfara.rstmanager.api.list.Page

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.auth.Role
import io.gitbub.nicolasfara.rstmanager.ui.{ AppBus, BusinessDay, MaterialsEditor, Notifications, Pagination, Paging, SubView, TableSort }
import io.gitbub.nicolasfara.rstmanager.ui.Components.*

/** What the materials tab shows in place of its list. */
enum MaterialTarget derives CanEqual:
  /** "+ Nuovo materiale" (Admin). */
  case New

  /** "Modifica" (Admin), on the snapshot the user clicked. */
  case Edit(material: MaterialResponse)

  /** The material sheet ("Movimento", Operator / "Movimenti", Viewer), focused on its form or on its movements. */
  case Sheet(material: MaterialResponse, focus: SheetFocus)

  /** "Carica da Excel" (Admin). */
  case Import

  /** "Aggiorna da Excel" (Admin). */
  case BulkUpdate
end MaterialTarget

/**
 * Material registry of the warehouse: internal code, unit of measure, customer price, and the MPNs it is bought as (each tied to a supplier). The
 * material suppliers are derived from the MPNs. Removing a material archives it, so it stays available to the history.
 *
 * The list (full width), searched, sorted and paged by the server, shows today's stock and value of each material — stacked cards below `lg`, a
 * compact table from `lg` (see [[MaterialCards]]) — with at most three actions per material: "Movimento" (Operator) and "Movimenti" (Viewer) open the
 * material sheet ([[MaterialSheetView]]: the movement form over the movements list) focused on the form or on the list, and "Modifica" (Admin) opens
 * [[MaterialFormView]], where the material is also archived. "+ Nuovo materiale", "Carica da Excel" (Admin, [[MaterialImportView]]), "Scarica per
 * aggiornare" (the update workbook), and "Aggiorna da Excel" (Admin, [[MaterialBulkUpdateView]]) sit in the list toolbar. Each one is a page shown in
 * place of the list ([[SubView]]): the list stays mounted, so search, page, sort, and filters survive, and going back restores the scroll and the
 * focus. The outcome of the last upload (import or update) stays above the list until dismissed.
 */
object MaterialsTab:

  /** A loaded page of the materials, and whether a search was asked for (an empty page then does not mean "no materials yet"). */
  private final case class ShownMaterials(page: Page[MaterialResponse], filtered: Boolean) derives CanEqual

  private val noMaterials: Paging.PageSlice[MaterialResponse] = Paging.slice(Nil, 0, Paging.defaultPageSize)

  def apply(): HtmlElement =
    val showArchived = Var(false)
    val lastImport = Var(Option.empty[MaterialImportResponse])
    val lastBulkUpdate = Var(Option.empty[MaterialBulkUpdateResponse])
    val downloading = Var(false)
    val downloadError = Var(Option.empty[ApiError])
    val view = SubView[MaterialTarget]()

    // The layout on screen: the compact table from `lg` up, the cards below; only that one is built.
    val wide = mediaMatches("(min-width: 1024px)")
    // Whole lists for the form pages (supplier selector, type suggestions): loaded only while one of them is open.
    val allMaterials = MaterialsEditor.activeMaterials()
    val suppliers = loadable(AppBus.warehouseTicks)(() => ApiClient.listSuppliers())
    val query = Var("")
    val pager = Pagination(Paging.defaultPageSize)
    val sort = TableSort.remote(pager)
    val materials: Signal[Option[ApiClient.Result[ShownMaterials]]] =
      pagedLoadable(AppBus.warehouseTicks, pager.query(query.signal, sort.current.signal).combineWith(showArchived.signal)) { (asked, archived) =>
        ApiClient.pageOfMaterials(asked, archived).map(_.map(ShownMaterials(_, asked.search.trim.nn.nonEmpty)))
      }

    def imported(summary: MaterialImportResponse): Unit =
      lastImport.set(Some(summary))
      Notifications.success(MaterialImport.confirmationText(summary))
      // The user may have left the page during the upload (and opened another one): close only the import page.
      view.closeIfShowing(MaterialTarget.Import)

    def bulkUpdated(summary: MaterialBulkUpdateResponse): Unit =
      lastBulkUpdate.set(Some(summary))
      Notifications.success(MaterialBulkUpdate.confirmationText(summary))
      view.closeIfShowing(MaterialTarget.BulkUpdate)

    def downloadTemplate(): Unit =
      if !downloading.now() then
        downloading.set(true)
        downloadError.set(None)
        ApiClient.downloadUpdateTemplate(BusinessDay.today()).foreach { result =>
          downloading.set(false)
          result.left.foreach(showBannerError(downloadError, "Download file di aggiornamento")(_))
        }

    def openUpload(target: MaterialTarget): Unit =
      lastImport.set(None)
      lastBulkUpdate.set(None)
      view.open(target)

    def renderPage(target: MaterialTarget): HtmlElement = target match
      case MaterialTarget.New => MaterialFormView(None, allMaterials, suppliers, () => view.close())
      case MaterialTarget.Edit(material) => MaterialFormView(Some(material), allMaterials, suppliers, () => view.close())
      case MaterialTarget.Sheet(material, focus) =>
        MaterialSheetView(material, focus, latest => view.replace(MaterialTarget.Edit(latest)), () => view.close())
      case MaterialTarget.Import => MaterialImportView(() => view.close(), imported)
      case MaterialTarget.BulkUpdate => MaterialBulkUpdateView(() => view.close(), bulkUpdated)

    // ---- List: cards below lg, compact table from lg -------------------------------------------

    /** The actions of a material (at most three): "Movimento" (Operator), "Movimenti" (Viewer), "Modifica" (Admin); an archived one only lists. */
    def actionButtons(material: MaterialResponse): List[Modifier[HtmlElement]] =
      List(
        Option.when(!material.archived)(
          roleGated(Role.Operator)(
            button(
              tpe := "button",
              cls := btnSmall,
              aria.label := s"Registra un movimento di ${material.internalCode}",
              "Movimento",
              onClick --> (_ => view.open(MaterialTarget.Sheet(material, SheetFocus.Movement))),
            ),
          ),
        ),
        roleGated(Role.Viewer)(
          button(
            tpe := "button",
            cls := btnSmall,
            aria.label := s"Movimenti di ${material.internalCode}",
            "Movimenti",
            onClick --> (_ => view.open(MaterialTarget.Sheet(material, SheetFocus.History))),
          ),
        ),
        Option.when(!material.archived)(
          roleGated(Role.Admin)(
            button(
              tpe := "button",
              cls := btnSmall,
              aria.label := s"Modifica ${material.internalCode}",
              "Modifica",
              onClick --> (_ => view.open(MaterialTarget.Edit(material))),
            ),
          ),
        ),
      )
    end actionButtons

    def renderCard(material: MaterialResponse): HtmlElement =
      MaterialCards.listCard(WarehouseViews.materialSummary(material), Nil)(actionButtons(material)*)

    def renderRow(material: MaterialResponse): HtmlElement =
      val summary = WarehouseViews.materialSummary(material)
      tr(
        cls := "border-b border-slate-100 align-top last:border-0",
        cls := (if material.archived then "bg-slate-50 text-slate-400" else ""),
        td(cls := "px-3 py-2", MaterialCards.materialCell(summary)),
        td(cls := "px-3 py-2 text-right", MaterialCards.stockCell(summary)),
        td(cls := "px-3 py-2 text-right", MaterialCards.valuePriceCell(summary)),
        td(cls := "px-3 py-2 text-slate-600", MaterialCards.suppliersCell(summary)),
        td(cls := "px-3 py-2", div(cls := "flex flex-col items-end gap-1.5", actionButtons(material))),
      )

    /** The outcome of the last upload over the list: `text`, the `problems` (when any) under a collapsed "Errori…" toggle, and "Chiudi". */
    def outcomeBanner(text: String, problems: Option[(Int, HtmlElement)], onClose: () => Unit): HtmlElement =
      div(
        role := "status",
        cls := "flex items-start justify-between gap-3 border-b border-emerald-200 bg-emerald-50 px-4 py-2 text-sm text-emerald-800",
        div(
          cls := "min-w-0",
          div(text),
          // The problems of the ignored materials stay at hand, to fix the file and load it again.
          problems.map { (count, list) =>
            detailsTag(
              cls := "mt-1 text-amber-800",
              summaryTag(cls := "cursor-pointer text-xs font-medium", s"Errori dei materiali ignorati ($count)"),
              list,
            )
          },
        ),
        button(
          tpe := "button",
          cls := "inline-flex min-h-10 shrink-0 items-center rounded-md px-2 py-0.5 text-xs font-medium text-emerald-700 hover:bg-emerald-100 md:min-h-0",
          "Chiudi",
          onClick --> (_ => onClose()),
        ),
      )

    val importBanner: Modifier[HtmlElement] =
      child.maybe <-- lastImport.signal.map(_.map { summary =>
        outcomeBanner(
          MaterialImport.confirmationText(summary),
          Option.when(summary.ignored.nonEmpty)(summary.problems.size -> MaterialImportView.problemsList(summary)),
          () => lastImport.set(None),
        )
      })

    val bulkUpdateBanner: Modifier[HtmlElement] =
      child.maybe <-- lastBulkUpdate.signal.map(_.map { summary =>
        outcomeBanner(
          MaterialBulkUpdate.confirmationText(summary),
          Option.when(summary.problems.nonEmpty)(summary.problems.size -> MaterialBulkUpdateView.problemsList(summary)),
          () => lastBulkUpdate.set(None),
        )
      })

    def materialsTable(list: List[MaterialResponse]): HtmlElement =
      div(
        // Below lg: stacked cards. From lg: the compact table.
        child <-- wide.map { onWide =>
          if !onWide then div(cls := "divide-y divide-slate-100 lg:hidden", list.map(renderCard))
          else
            div(
              cls := "hidden overflow-x-auto lg:block",
              table(
                cls := "w-full text-sm",
                thead(
                  cls := "border-b border-slate-200 bg-slate-50 text-left text-xs uppercase tracking-wide text-slate-500",
                  tr(
                    sort.header(
                      "px-3 py-2",
                      Columns.code -> "Codice",
                      Columns.description -> "Descrizione",
                      Columns.materialType -> "Tipo",
                      Columns.unit -> "UdM",
                    ),
                    sort.header(Columns.stock, "Giacenza", "px-3 py-2 text-right"),
                    sort.header("px-3 py-2 text-right", Columns.value -> "Valore", Columns.price -> "Prezzo"),
                    sort.header(Columns.suppliers, "Fornitori", "px-3 py-2"),
                    th(cls := "px-3 py-2", span(cls := "sr-only", "Azioni")),
                  ),
                ),
                tbody(list.map(renderRow)),
              ),
            )
        },
      )

    def tableCard: HtmlElement =
      card(
        cls := "overflow-hidden",
        div(
          cls := "space-y-2 border-b border-slate-100 p-3",
          div(
            cls := "flex flex-wrap items-center gap-2",
            div(cls := "w-full sm:w-80", searchBox(query, "Cerca per codice, descrizione, MPN, fornitore…", pager)),
            label(
              cls := "inline-flex min-h-10 items-center gap-2 text-xs font-medium text-slate-600 sm:mr-auto lg:min-h-0",
              input(typ := "checkbox", checked <-- showArchived.signal, onChange.mapToChecked --> { show => showArchived.set(show); pager.reset() }),
              "Mostra archiviati",
            ),
            roleGated(Role.Admin)(
              button(
                tpe := "button",
                cls := s"$btnGhost min-h-10 md:min-h-0",
                "Carica da Excel",
                title := "Carica materiali da un file Excel",
                onClick --> (_ => openUpload(MaterialTarget.Import)),
              ),
            ),
            roleGated(Role.Admin)(
              button(
                tpe := "button",
                cls := s"$btnGhost min-h-10 md:min-h-0 disabled:opacity-40",
                title := "Scarica tutti i materiali in un file Excel da modificare e ricaricare con «Aggiorna da Excel»",
                child.text <-- downloading.signal.map(busy => if busy then "Download…" else "Scarica per aggiornare"),
                disabled <-- downloading.signal,
                onClick --> (_ => downloadTemplate()),
              ),
            ),
            roleGated(Role.Admin)(
              button(
                tpe := "button",
                cls := s"$btnGhost min-h-10 md:min-h-0",
                "Aggiorna da Excel",
                title := "Aggiorna i materiali esistenti da un file Excel",
                onClick --> (_ => openUpload(MaterialTarget.BulkUpdate)),
              ),
            ),
            roleGated(Role.Admin)(
              button(
                tpe := "button",
                cls := s"$btnPrimary min-h-10 md:min-h-0",
                "+ Nuovo materiale",
                onClick --> (_ => view.open(MaterialTarget.New)),
              ),
            ),
          ),
          div(
            cls := "lg:hidden",
            sort.picker(
              List(
                Columns.code -> "Codice",
                Columns.description -> "Descrizione",
                Columns.materialType -> "Tipologia",
                Columns.unit -> "UdM",
                Columns.stock -> "Giacenza",
                Columns.value -> "Valore",
                Columns.price -> "Prezzo cliente",
                Columns.suppliers -> "Fornitori",
              ),
            ),
          ),
        ),
        child.maybe <-- downloadError.signal.map(
          _.map(err => div(cls := "border-b border-slate-100 p-3", errorBanner(err, () => downloadError.set(None)))),
        ),
        importBanner,
        bulkUpdateBanner,
        renderResult(materials) { shown =>
          if shown.page.items.nonEmpty then materialsTable(shown.page.items)
          else if shown.filtered then div(cls := "p-4", emptyState("Nessun materiale corrisponde alla ricerca."))
          else div(cls := "p-4", emptyState("Nessun materiale in magazzino."))
        },
        // Outside the rows, which are rebuilt on every load: the arrow just used keeps the keyboard focus.
        pager.controls(materials.loadedOr(noMaterials)(shown => Paging.of(shown.page))),
      )

    div(
      div(view.listMods, tableCard),
      view.page(renderPage),
    )
  end apply
end MaterialsTab
