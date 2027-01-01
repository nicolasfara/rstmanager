package io.gitbub.nicolasfara.rstmanager.ui.employees

import scala.concurrent.ExecutionContext.Implicits.global

import io.github.nicolasfara.rstmanager.api.Dtos.*

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.auth.Role
import io.gitbub.nicolasfara.rstmanager.ui.{ AppBus, BusinessDay, FormFocus, Notifications, Pagination, Paging, SubView }
import io.gitbub.nicolasfara.rstmanager.ui.Components.*

/**
 * Company calendar ("Calendario aziendale"): the closures in which nobody works, either a period (first and last day inclusive) or a day recurring
 * every year. A closure wins over any hours override, and every change triggers a planning recalculation.
 *
 * The list is full width; "+ Nuova chiusura" and "Modifica" open the closure form page ([[ClosureFormView]]) in its place ([[SubView]]).
 */
object CompanyCalendarTab:

  private[employees] val explanation =
    "Nei giorni di chiusura nessun dipendente è disponibile, anche con un override «Giorno lavorativo». La pianificazione si ricalcola da sola."

  private val listErrorId = "closures-list-error"

  def apply(): HtmlElement =
    val view = SubView[ClosureFormView.Target]()
    val pageError = Var(Option.empty[ApiError])
    val pendingDelete = Var(Option.empty[ClosureResponse])

    val data = loadable(AppBus.calendarTicks)(() => ApiClient.listClosures())
    val periodsPager = Pagination(Paging.defaultPageSize)
    val annualsPager = Pagination(Paging.defaultPageSize)

    def open(target: ClosureFormView.Target): Unit =
      pageError.set(None)
      view.open(target)

    def delete(c: ClosureResponse): Unit =
      ApiClient.deleteClosure(c.id).foreach {
        case Right(_) =>
          Notifications.success(s"Chiusura ${c.reason} eliminata")
          AppBus.mutatedCalendar()
        case Left(err) =>
          showBannerError(pageError, "Eliminazione chiusura aziendale")(err)
          FormFocus.focus(listErrorId)
      }

    val confirmDeleteModal =
      confirmDialog(
        isOpen = pendingDelete.signal.map(_.isDefined),
        titleText = pendingDelete.signal.map(_.fold("")(c => s"Eliminare la chiusura «${c.reason}»?")),
        message = pendingDelete.signal.map(
          _.fold("")(c => s"${CompanyCalendarView.describe(c)}: quei giorni tornano lavorativi. L'operazione non è reversibile."),
        ),
        confirmLabel = "Elimina",
        tone = DialogTone.Danger,
        onCancel = () => pendingDelete.set(None),
        onConfirm = () => pendingDelete.now().foreach { c => delete(c); pendingDelete.set(None) },
      )

    def row(c: ClosureResponse, dimmed: Boolean): HtmlElement =
      div(
        cls := s"flex flex-wrap items-center justify-between gap-3 px-4 py-2${if dimmed then " opacity-60" else ""}",
        div(
          cls := "min-w-0",
          div(cls := "font-medium text-slate-800", c.reason),
          div(cls := "text-xs tabular-nums text-slate-500", CompanyCalendarView.describe(c), if dimmed then " · conclusa" else ""),
        ),
        roleGated(Role.Admin)(
          div(
            cls := s"flex shrink-0 gap-2 $touchChildrenCls",
            button(tpe := "button", cls := btnSmall, "Modifica", onClick --> (_ => open(ClosureFormView.Target.Edit(c)))),
            button(tpe := "button", cls := btnDanger, "Elimina", onClick --> (_ => pendingDelete.set(Some(c)))),
          ),
        ),
      )

    def section(title: String, emptyText: String, closures: List[ClosureResponse], pager: Pagination)(
        dimmed: ClosureResponse => Boolean,
    ): HtmlElement =
      div(
        div(cls := "border-b border-slate-100 bg-slate-50 px-4 py-2 text-xs font-semibold uppercase tracking-wide text-slate-500", title),
        if closures.isEmpty then div(cls := "px-4 py-3 text-xs text-slate-400", emptyText)
        else pager.view(closures)(shown => div(cls := "divide-y divide-slate-100", shown.map(c => row(c, dimmed(c))))),
      )

    div(
      div(
        cls := "space-y-4",
        view.listMods,
        child.maybe <-- pageError.signal.map(_.map(err => errorBanner(err, () => pageError.set(None)).amend(idAttr := listErrorId))),
        card(
          cls := "overflow-hidden",
          div(
            cls := "flex flex-wrap items-center gap-3 border-b border-slate-100 p-3",
            p(cls := "min-w-0 flex-1 text-xs text-slate-500", explanation),
            roleGated(Role.Admin)(
              button(
                tpe := "button",
                cls := s"$btnPrimary min-h-10 shrink-0 md:min-h-0",
                "+ Nuova chiusura",
                onClick --> (_ => open(ClosureFormView.Target.New)),
              ),
            ),
          ),
          renderResult(data) { closures =>
            if closures.isEmpty then div(cls := "p-4", emptyState("Nessuna chiusura aziendale."))
            else
              val today = BusinessDay.today()
              div(
                section("Periodi", "Nessun periodo di chiusura.", CompanyCalendarView.periods(closures, today), periodsPager)(
                  CompanyCalendarView.isPast(_, today),
                ),
                section("Ricorrenze annuali", "Nessuna ricorrenza annuale.", CompanyCalendarView.annuals(closures), annualsPager)(_ => false),
              )
          },
        ),
      ),
      view.page(target => ClosureFormView(target, data, () => view.closeIfShowing(target))),
      confirmDeleteModal,
    )
  end apply
end CompanyCalendarTab
