package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.Equality.given
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.api.Dtos.*
import io.gitbub.nicolasfara.rstmanager.auth.Role
import io.gitbub.nicolasfara.rstmanager.ui.Components.*

/**
 * Full page of one manufacturing of an order, shown in place of the planning board (see [[SubView]]): its status and aggregated progress, and its
 * tasks as a dependency graph ([[TaskGraph]]). An Operator can mark a single task completed (after a confirmation listing the tasks it transitively
 * depends on that are still open, completed with it) or complete the whole manufacturing, closing its open tasks with it; a Viewer sees the same page
 * read-only (UI gating is cosmetic, the server enforces it).
 *
 * The order is loaded on its own and reloaded in place on the orders tick, so the page follows the mutations made here and elsewhere.
 */
object ManufacturingDetailView:

  /**
   * The manufacturing to show, with the labels the opener already knows (a snapshot for the header: order number, manufacturing code, customer), so
   * the header is complete before the order loads.
   */
  final case class ManufacturingTarget(
      orderId: UUID,
      manufacturingId: UUID,
      orderNumber: String,
      manufacturingCode: String,
      customerName: Option[String],
  ) derives CanEqual

  /**
   * A task waiting for the confirmation that it is completed together with the tasks it transitively depends on that are still open
   * (`openDependencies`, names), and what that closes with it: the manufacturing and, when it is the last open one, the order (its number).
   */
  private final case class PendingTask(
      task: ScheduledTaskDto,
      name: String,
      openDependencies: List[String],
      completesManufacturing: Boolean,
      completesOrder: Option[String],
  )

  /** The page of `target`; `onExit` goes back to the board. */
  def apply(target: ManufacturingTarget, onExit: () => Unit): HtmlElement =
    val orderData = loadable(AppBus.ordersTicks)(() => ApiClient.getOrder(target.orderId))
    val catalogNames: Signal[Map[UUID, String]] = loadable(AppBus.tasksTicks)(() => ApiClient.listTasks()).map {
      case Some(Right(list)) => list.map(t => t.id -> t.name).toMap
      case _ => Map.empty
    }
    val employeeNames: Signal[Map[UUID, String]] = loadable(AppBus.employeesTicks)(() => ApiClient.listEmployees()).map {
      case Some(Right(list)) => list.map(e => e.id -> s"${e.name} ${e.surname}").toMap
      case _ => Map.empty
    }
    val loadedOrder: Signal[Option[OrderResponse]] = orderData.map {
      case Some(Right(order)) => Some(order)
      case _ => None
    }
    val manufacturing: Signal[Option[ManufacturingResponse]] = loadedOrder.map(_.flatMap(_.manufacturings.find(_.id == target.manufacturingId)))
    // Only an editable order accepts task changes; a completed manufacturing has nothing left to complete.
    val canComplete: Signal[Boolean] = loadedOrder.combineWith(manufacturing).map { (order, found) =>
      order.exists(o => OrderStatus.isEditable(o.status)) && found.exists(_.status != "completed")
    }

    val busy = Var(false)
    val actionError = Var(Option.empty[ApiError])
    val pendingTask = Var(Option.empty[PendingTask])
    val confirmingManufacturing = Var(false)

    def nameOf(names: Map[UUID, String])(task: ScheduledTaskDto): String = names.getOrElse(task.taskId, Formats.shortId(task.taskId))

    /** Runs one mutation at a time: on success a toast and the orders tick (the board converges on the settle ticks); on failure the error banner. */
    def run(request: () => Future[ApiClient.Result[OrderResponse]], context: String, successMessage: OrderResponse => String): Unit =
      if !busy.now() then
        busy.set(true)
        actionError.set(None)
        request().foreach {
          case Right(updated) =>
            busy.set(false)
            Notifications.success(successMessage(updated))
            AppBus.mutatedOrders()
          case Left(err) =>
            busy.set(false)
            showError(actionError, context)(err)
        }

    /** The order number when every manufacturing but this one is already completed, so completing this one completes the order. */
    def lastOpenManufacturingOf(order: OrderResponse): Option[String] =
      Option.when(order.manufacturings.forall(m => m.id == target.manufacturingId || m.status == "completed"))(order.number)

    /** Completes `task` with its open dependencies (`dependencyCount`, transitively); the toast names what the server completed with it. */
    def completeTask(task: ScheduledTaskDto, name: String, dependencyCount: Int): Unit =
      run(
        () => ApiClient.completeTaskWithDependencies(target.orderId, target.manufacturingId, task.id),
        "Completamento task",
        updated =>
          ManufacturingCompletion.taskCompletedMessage(
            name,
            dependencyCount,
            updated.manufacturings.exists(m => m.id == target.manufacturingId && m.status == "completed"),
            Option.when(updated.status == "completed")(updated.number),
          ),
      )

    def requestCompleteTask(pending: PendingTask): Unit =
      if pending.openDependencies.isEmpty then completeTask(pending.task, pending.name, 0) else pendingTask.set(Some(pending))

    def completeManufacturing(): Unit =
      confirmingManufacturing.set(false)
      run(
        () => ApiClient.completeManufacturing(target.orderId, target.manufacturingId),
        "Completamento lavorazione",
        _ => s"Lavorazione ${target.manufacturingCode} completata",
      )

    def taskCard(
        order: OrderResponse,
        mfg: ManufacturingResponse,
        layout: TaskGraphLayout.Layout,
        names: Map[UUID, String],
        employees: Map[UUID, String],
        editable: Boolean,
    )(task: ScheduledTaskDto): HtmlElement =
      val name = nameOf(names)(task)
      val completed = TaskGraphLayout.isCompleted(task)
      val openDependencies = layout.openDependenciesOf(task).map(nameOf(names))
      def pending(): PendingTask =
        val ancestors = layout.openAncestorsOf(task)
        val closesManufacturing = ManufacturingCompletion.completesManufacturing(mfg.tasks, (task :: ancestors).map(_.id).toSet)
        PendingTask(task, name, ancestors.map(nameOf(names)), closesManufacturing, lastOpenManufacturingOf(order).filter(_ => closesManufacturing))
      val toneCls =
        if completed then "border-emerald-200 border-l-emerald-500"
        else if task.status == "in_progress" then "border-sky-200 border-l-sky-500"
        else "border-slate-200 border-l-slate-300"
      div(
        cls := s"rounded-lg border border-l-4 bg-white p-2.5 shadow-sm $toneCls",
        div(
          cls := "flex items-start justify-between gap-2",
          span(cls := "min-w-0 break-words text-sm font-semibold leading-snug text-slate-900", name),
          statusBadge(task.status),
        ),
        div(
          cls := "mt-2",
          progressBar(Signal.fromValue(Some((task.completedMinutes.getOrElse(0), task.expectedMinutes))), "bg-slate-100", "Ore svolte / ore totali"),
        ),
        task.preferredEmployeeId
          .orElse(mfg.preferredEmployeeId)
          .map(id => div(cls := "mt-1.5 truncate text-xs text-slate-500", s"Preferito: ${employees.getOrElse(id, Formats.shortId(id))}")),
        if completed then task.completionDate.map(day => div(cls := "mt-1.5 text-xs text-slate-500", s"Completato il ${Formats.date(day)}"))
        else
          Option.when(openDependencies.nonEmpty)(
            div(cls := "mt-1.5 break-words text-xs text-amber-700", s"In attesa di: ${openDependencies.mkString(", ")}"),
          )
        ,
        if completed || !editable then emptyNode
        else
          roleGated(Role.Operator)(
            button(
              tpe := "button",
              cls := s"$btnSmall mt-2 min-h-10 w-full justify-center disabled:cursor-not-allowed disabled:opacity-40 md:min-h-0",
              aria.label := s"Segna completato il task $name",
              disabled <-- busy.signal,
              "Segna completato",
              onClick --> (_ => requestCompleteTask(pending())),
            ),
          ),
      )
    end taskCard

    def body(order: OrderResponse): HtmlElement =
      order.manufacturings.find(_.id == target.manufacturingId) match
        case None => div(warningNote("La lavorazione non fa più parte di questo ordine."))
        case Some(mfg) =>
          val editable = OrderStatus.isEditable(order.status)
          val layout = TaskGraphLayout.layout(mfg.tasks, mfg.dependencies)
          val (done, total) = ManufacturingCompletion.progress(mfg.tasks)
          val openCount = ManufacturingCompletion.openTasks(mfg.tasks).size
          div(
            cls := "space-y-6",
            if editable then emptyNode
            else infoNote(s"L'ordine è «${OrderStatus.label(order.status)}»: la lavorazione è in sola lettura."),
            formSection("Riepilogo", "")(
              mfg.description.map(_.trim.nn).filter(_.nonEmpty).map(desc => p(cls := "text-sm text-slate-600", desc)),
              div(
                cls := "grid grid-cols-1 gap-x-6 gap-y-3 sm:grid-cols-2 lg:grid-cols-4",
                readField("Ordine", order.number),
                readField("Cliente", target.customerName.getOrElse("—")),
                readField("Consegna lavorazione", Formats.date(mfg.completionDate)),
                readField("Task aperti", s"$openCount di ${mfg.tasks.size}"),
              ),
              div(
                cls := "space-y-1",
                div(cls := "text-xs font-medium text-slate-500", "Avanzamento (ore svolte / ore previste)"),
                progressBar(Signal.fromValue(Some((done, total))), "bg-slate-100", "Ore svolte / ore previste della lavorazione"),
              ),
            ),
            formSection(
              "Task e dipendenze",
              "Task ordinati per fase: ognuno dipende dai task collegati dalle frecce (su schermo piccolo, quelli in «Dipende da»).",
            )(
              if mfg.tasks.isEmpty then emptyState("Nessun task in questa lavorazione.")
              else
                div(
                  child <-- catalogNames.combineWith(employeeNames).map { (names, employees) =>
                    TaskGraph(layout, taskCard(order, mfg, layout, names, employees, editable), nameOf(names))
                  },
                ),
            ),
          )
    end body

    val completeButton: HtmlElement =
      button(
        tpe := "button",
        cls := s"$btnPrimary min-h-10 md:min-h-0",
        disabled <-- canComplete.combineWith(busy.signal).map((allowed, running) => !allowed || running),
        child.text <-- busy.signal.map(running => if running then "Salvataggio…" else "Completa lavorazione"),
        onClick --> (_ => confirmingManufacturing.set(true)),
      )

    val header = PageHeader(
      "← Torna alla pianificazione",
      onExit,
      manufacturing.map(found => s"Lavorazione ${found.fold(target.manufacturingCode)(_.code)}"),
      context = List("Pianificazione", (s"Ordine ${target.orderNumber}" :: target.customerName.toList).mkString(" · ")),
      status = child.maybe <-- manufacturing.map(_.map(found => statusBadge(found.status))),
      actions = roleGated(Role.Operator)(completeButton),
      requiredLegend = false,
    )

    val openTaskNames: Signal[List[String]] = manufacturing.combineWith(catalogNames).map { (found, names) =>
      found.fold(Nil)(mfg => ManufacturingCompletion.openTasks(TaskGraphLayout.layout(mfg.tasks, mfg.dependencies).ordered).map(nameOf(names)))
    }
    // The order completed with this manufacturing: its number when every other manufacturing is already completed.
    val completesOrder: Signal[Option[String]] = loadedOrder.map(_.flatMap(lastOpenManufacturingOf))

    formPage(header)(
      formColumn("max-w-6xl")(
        child.maybe <-- actionError.signal.map(_.map(err => errorBanner(err, () => actionError.set(None)))),
        renderResult(orderData)(body),
      ),
      confirmDialog(
        pendingTask.signal.map(_.isDefined),
        Signal.fromValue("Completare anche le dipendenze?"),
        pendingTask.signal.map(
          _.fold("")(pending =>
            ManufacturingCompletion
              .completeWithDependenciesMessage(pending.name, pending.openDependencies, pending.completesManufacturing, pending.completesOrder),
          ),
        ),
        pendingTask.signal.map(pending => ManufacturingCompletion.completeWithDependenciesLabel(pending.fold(0)(_.openDependencies.size))),
        DialogTone.Danger,
        () => pendingTask.set(None),
        () =>
          pendingTask.now().foreach(pending => completeTask(pending.task, pending.name, pending.openDependencies.size))
          pendingTask.set(None),
      ),
      confirmDialog(
        confirmingManufacturing.signal,
        manufacturing.map(found => s"Completare la lavorazione ${found.fold(target.manufacturingCode)(_.code)}?"),
        openTaskNames.combineWith(completesOrder).map(ManufacturingCompletion.completeManufacturingMessage),
        "Completa lavorazione",
        DialogTone.Danger,
        () => confirmingManufacturing.set(false),
        () => completeManufacturing(),
      ),
    )
  end apply
end ManufacturingDetailView
