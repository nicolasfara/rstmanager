package io.gitbub.nicolasfara.rstmanager.ui.employees

import scala.concurrent.ExecutionContext.Implicits.global

import io.github.nicolasfara.rstmanager.api.Dtos.*
import io.github.nicolasfara.rstmanager.api.list.ListSearch

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.auth.Role
import io.gitbub.nicolasfara.rstmanager.ui.{ AppBus, FormFocus, Names, Notifications, Pagination, Paging, SubView }
import io.gitbub.nicolasfara.rstmanager.ui.Components.*

/**
 * Employee registry: a full-width list, and one form page for creating or editing an employee ([[EmployeeFormView]], through a [[SubView]]). The page
 * edits the registry data and the hours overrides (ferie e variazioni orarie) together: one "Salva modifiche" sends the whole record.
 */
object EmployeesTab:

  private val listErrorId = "emp-list-error"

  def apply(): HtmlElement =
    val view = SubView[EmployeeFormView.Target]()
    val pageError = Var(Option.empty[ApiError])
    val pendingDelete = Var(Option.empty[EmployeeResponse])

    val data = loadable(AppBus.employeesTicks)(() => ApiClient.listEmployees())
    val query = Var("")
    val pager = Pagination(Paging.defaultPageSize)

    val closures: Signal[List[ClosureResponse]] =
      loadable(AppBus.calendarTicks)(() => ApiClient.listClosures()).loadedOr(List.empty[ClosureResponse])(identity)

    def open(target: EmployeeFormView.Target): Unit =
      pageError.set(None)
      view.open(target)

    def deleteEmployee(emp: EmployeeResponse): Unit =
      ApiClient.deleteEmployee(emp.id).foreach {
        case Right(_) =>
          Notifications.success(s"Dipendente ${Names.employee(emp)} eliminato")
          AppBus.mutatedEmployees()
        case Left(err) =>
          showBannerError(pageError, "Eliminazione dipendente")(err)
          FormFocus.focus(listErrorId)
      }

    val confirmDeleteModal =
      confirmDialog(
        isOpen = pendingDelete.signal.map(_.isDefined),
        titleText = pendingDelete.signal.map(_.fold("")(e => s"Eliminare il dipendente «${Names.employee(e)}»?")),
        message = Signal.fromValue("Il dipendente viene rimosso dall'anagrafica. L'operazione non è reversibile."),
        confirmLabel = "Elimina",
        tone = DialogTone.Danger,
        onCancel = () => pendingDelete.set(None),
        onConfirm = () => pendingDelete.now().foreach { e => deleteEmployee(e); pendingDelete.set(None) },
      )

    def employeeRow(emp: EmployeeResponse): HtmlElement =
      div(
        cls := "flex flex-wrap items-start justify-between gap-3 px-4 py-3",
        div(
          cls := "min-w-0",
          div(cls := "font-medium text-slate-800", Names.employee(emp)),
          div(cls := "text-xs text-slate-500", EmployeeForm.describeContract(emp.contract)),
          div(
            cls := "mt-0.5 text-xs text-slate-400",
            s"Budget ${emp.budgetWeeklyHours}h/sett · ${emp.overrides.size} override",
          ),
        ),
        roleGated(Role.Admin)(
          div(
            cls := s"flex flex-wrap justify-end gap-2 $touchChildrenCls",
            button(tpe := "button", cls := btnSmall, "Modifica", onClick --> (_ => open(EmployeeFormView.Target.Edit(emp, false)))),
            button(
              tpe := "button",
              cls := btnSmall,
              aria.label := s"Override di ${Names.employee(emp)}",
              "Override",
              onClick --> (_ => open(EmployeeFormView.Target.Edit(emp, true))),
            ),
            button(tpe := "button", cls := btnDanger, "Elimina", onClick --> (_ => pendingDelete.set(Some(emp)))),
          ),
        ),
      )

    div(
      div(
        cls := "space-y-4",
        view.listMods,
        child.maybe <-- pageError.signal.map(_.map(err => errorBanner(err, () => pageError.set(None)).amend(idAttr := listErrorId))),
        card(
          cls := "overflow-hidden",
          div(
            cls := "flex flex-wrap items-center gap-2 border-b border-slate-100 p-3",
            div(cls := "min-w-0 flex-1 basis-64", searchBox(query, "Cerca dipendente per nome o cognome…", pager)),
            roleGated(Role.Admin)(
              button(
                tpe := "button",
                cls := s"$btnPrimary min-h-10 shrink-0 md:min-h-0",
                "+ Nuovo dipendente",
                onClick --> (_ => open(EmployeeFormView.Target.New)),
              ),
            ),
          ),
          renderResult(data) { all =>
            if all.isEmpty then div(cls := "p-4", emptyState("Nessun dipendente."))
            else
              searchedPages(Signal.fromValue(all), query.signal, ListSearch.employee, pager, "Nessun dipendente corrisponde alla ricerca.") {
                employees => div(cls := "divide-y divide-slate-100", employees.map(employeeRow))
              }
          },
        ),
      ),
      view.page(target => EmployeeFormView(target, data, closures, () => view.closeIfShowing(target))),
      confirmDeleteModal,
    )
  end apply
end EmployeesTab
