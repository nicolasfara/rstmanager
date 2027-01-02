package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global

import io.github.nicolasfara.rstmanager.api.Dtos.*
import io.github.nicolasfara.rstmanager.api.list.TaskList.Columns

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.auth.Role
import io.gitbub.nicolasfara.rstmanager.ui.Components.*

/**
 * Catalog of reusable tasks (name, description, required hours) referenced when building orders: a full-width, searched and paged list; "+ Nuovo
 * task" and "Modifica" open the [[TaskFormView]] page in its place.
 */
object TasksPage:

  private val listErrorId = "task-list-error"

  def apply(): HtmlElement =
    val view = SubView[TaskTarget]()
    // A refused delete (e.g. the task is used by catalog manufacturings), shown as a dismissible banner over the list.
    val listError = Var(Option.empty[ApiError])

    /** Opens the form page of `target`; a list message (e.g. a refused delete) would be stale on return, so it goes. */
    def openPage(target: TaskTarget): Unit =
      listError.set(None)
      view.open(target)
    // Task awaiting delete confirmation (double-check before the destructive action).
    val confirmDelete = Var(Option.empty[TaskResponse])

    val employeesData = loadable(AppBus.employeesTicks)(() => ApiClient.allEmployees())
    val employeeOptions: Signal[List[(String, String)]] = employeesData.loadedOr(List("" -> "—"))(Names.employeeOptions(_, "— nessuno —"))
    val employeeNames: Signal[Map[UUID, String]] = employeesData.loadedOr(Map.empty[UUID, String])(_.map(e => e.id -> Names.employee(e)).toMap)

    /** The name of the default employee of `task`, if it has one that is still listed. */
    def employeeName(names: Map[UUID, String], task: TaskResponse): Option[String] = task.defaultEmployeeId.flatMap(names.get)

    def delete(task: TaskResponse): Unit =
      ApiClient.deleteTask(task.id).foreach {
        case Right(_) =>
          listError.set(None)
          Notifications.success(s"Task ${task.name} eliminato")
          AppBus.mutatedTasks()
        case Left(err) =>
          val shown =
            if err.code == "task-in-use" then err.copy(message = s"Impossibile eliminare il task «${task.name}»: è usato in queste lavorazioni")
            else err
          showBannerError(listError, "Eliminazione task")(shown)
          FormFocus.focus(listErrorId)
      }

    val query = Var("")
    val pager = Pagination(Paging.defaultPageSize)
    val sort = TableSort.remote(pager)
    val data: Signal[Option[ApiClient.Result[ShownPage[TaskResponse]]]] =
      pagedLoadable(AppBus.tasksTicks.combineWith(AppBus.employeesTicks), pager.query(query.signal, sort.current.signal)) { asked =>
        ApiClient.pageOfTasks(asked).map(_.map(ShownPage.answering(asked)))
      }

    def defaultEmployeeLabel(task: TaskResponse): Signal[String] = employeeNames.map(names => employeeName(names, task).getOrElse("—"))

    // The layout on screen: the table from `md` up, the cards below; only that one is built.
    val desktop = isDesktopSignal

    def actionButtons(task: TaskResponse): List[HtmlElement] =
      List(
        button(tpe := "button", cls := btnSmall, "Modifica", onClick --> (_ => openPage(TaskTarget.Edit(task)))),
        button(tpe := "button", cls := btnDanger, "Elimina", onClick --> (_ => confirmDelete.set(Some(task)))),
      )

    def renderRow(task: TaskResponse): HtmlElement =
      tr(
        cls := "border-b border-slate-100 last:border-0",
        td(cls := "px-4 py-2 font-medium text-slate-800", task.name),
        td(cls := "px-4 py-2 text-slate-500", task.description.getOrElse("—")),
        td(cls := "px-4 py-2 tabular-nums", s"${Formats.duration(task.requiredMinutes)}h"),
        td(cls := "px-4 py-2 text-slate-500", child.text <-- defaultEmployeeLabel(task)),
        td(
          cls := "px-4 py-2 text-right",
          roleGated(Role.Admin)(div(cls := "flex justify-end gap-2", actionButtons(task))),
        ),
      )

    def renderCard(task: TaskResponse): HtmlElement =
      div(
        cls := "space-y-3 p-4",
        div(
          cls := "flex items-start justify-between gap-3",
          div(
            cls := "min-w-0",
            div(cls := "break-words font-medium text-slate-800", task.name),
            task.description.map(d => div(cls := "mt-1 break-words text-sm text-slate-500", d)).getOrElse(emptyNode),
          ),
          div(
            cls := "shrink-0 text-right",
            div(cls := "text-xs font-medium text-slate-500", "Durata"),
            div(cls := "text-sm tabular-nums text-slate-800", s"${Formats.duration(task.requiredMinutes)}h"),
          ),
        ),
        div(
          cls := "text-sm text-slate-600",
          span(cls := "text-xs font-medium text-slate-500", "Dipendente predefinito: "),
          span(child.text <-- defaultEmployeeLabel(task)),
        ),
        roleGated(Role.Admin)(div(cls := cardActionsCls, actionButtons(task))),
      )

    // Double-check before the destructive delete.
    val confirmDeleteDialog =
      confirmDialog(
        isOpen = confirmDelete.signal.map(_.isDefined),
        titleText = confirmDelete.signal.map(_.fold("")(t => s"Eliminare il task «${t.name}»?")),
        message = Signal.fromValue("Il task viene rimosso dal catalogo. L'operazione non è reversibile."),
        confirmLabel = "Elimina",
        tone = DialogTone.Danger,
        onCancel = () => confirmDelete.set(None),
        onConfirm = () => confirmDelete.now().foreach { t => delete(t); confirmDelete.set(None) },
      )

    div(
      div(
        view.listMods,
        RegistryPage.listHeader("Catalogo task", "+ Nuovo task", () => openPage(TaskTarget.New)),
        RegistryPage.listError(listError, listErrorId),
        card(
          cls := "overflow-hidden",
          div(
            cls := "space-y-2 border-b border-slate-100 p-3",
            searchBox(query, "Cerca per nome, descrizione, dipendente…", pager),
            div(
              cls := "md:hidden",
              sort.picker(
                List(Columns.name -> "Nome", Columns.description -> "Descrizione", Columns.duration -> "Durata", Columns.employee -> "Dipendente"),
              ),
            ),
          ),
          pagedRows(data, pager, "Nessun task nel catalogo.", "Nessun task corrisponde alla ricerca.") { tasks =>
            div(
              // Mobile: stacked cards. Desktop (md+): the table.
              child <-- desktop.map { onDesktop =>
                if !onDesktop then div(cls := "divide-y divide-slate-100 md:hidden", tasks.map(renderCard))
                else
                  div(
                    cls := "hidden overflow-x-auto md:block",
                    table(
                      cls := "w-full text-sm",
                      thead(
                        cls := "border-b border-slate-200 bg-slate-50 text-left text-xs uppercase tracking-wide text-slate-500",
                        tr(
                          sort.header(Columns.name, "Nome", "px-4 py-2"),
                          sort.header(Columns.description, "Descrizione", "px-4 py-2"),
                          sort.header(Columns.duration, "Durata", "px-4 py-2"),
                          sort.header(Columns.employee, "Dipendente", "px-4 py-2"),
                          th(cls := "px-4 py-2"),
                        ),
                      ),
                      tbody(tasks.map(renderRow)),
                    ),
                  )
              },
            )
          },
        ),
      ),
      view.page(target => TaskFormView(target, employeeOptions, () => view.close())),
      confirmDeleteDialog,
    )
  end apply
end TasksPage
