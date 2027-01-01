package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.*

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.Equality.given
import io.gitbub.nicolasfara.rstmanager.ui.Components.*
import io.gitbub.nicolasfara.rstmanager.ui.OrderDrafts.{ TaskField, TaskState }
import io.gitbub.nicolasfara.rstmanager.ui.OrderEditDraft.{ EditField, MfgPart, MfgRow, TaskPart, TaskRow }
import io.gitbub.nicolasfara.rstmanager.ui.OrderEditState.*

/** The manufacturing cards of [[OrderEditView]]: a new manufacturing, a saved one (editable, with its tasks) and a read-only one (Detail). */
private[ui] final class OrderEditCards(state: OrderEditState):
  import OrderEditCards.*
  import state.*

  def renderNew(m: MfgDraft): HtmlElement =
    OrderMfgDraftCard(
      cardContext,
      m,
      emptyMod,
      div(
        cls := "space-y-3 border-t border-slate-100 pt-3",
        cardError(s"n-${m.key}"),
        div(
          cls := "flex flex-col-reverse gap-2 sm:flex-row sm:items-center sm:justify-end",
          p(cls := "text-xs text-slate-500 sm:mr-auto", "La lavorazione viene aggiunta subito all'ordine salvato."),
          button(tpe := "button", cls := s"$btnGhost min-h-10 justify-center md:min-h-0", "Annulla", onClick --> (_ => requestRemoveNew(m.key))),
          button(
            tpe := "button",
            cls := s"$btnPrimary min-h-10 justify-center md:min-h-0",
            disabled <-- structuralDisabled,
            child.text <-- busy.signal.map(isBusy => if isBusy then "Aggiunta…" else "Aggiungi all'ordine"),
            onClick --> (_ => addToOrder(m)),
          ),
        ),
      ),
    )

  // ---- Saved manufacturing card ------------------------------------------------------------------

  val employeeLabel: Signal[String => String] =
    deps.employeeOptions.map(list => id => list.collectFirst { case (value, labelText) if value == id => labelText }.getOrElse("—"))

  def renderTaskRow(
      mfgId: UUID,
      initialRow: TaskRow,
      taskSignal: Signal[TaskRow],
      siblings: Signal[List[TaskRow]],
      onlyTask: Signal[Boolean],
  ): HtmlElement =
    val taskId = initialRow.id
    val templateId = initialRow.templateTaskId
    def field(part: TaskPart): EditField = EditField.Task(mfgId, taskId, part)
    def set(change: OrderEditDraft.TaskValues => OrderEditDraft.TaskValues): Unit =
      draft.update(d => OrderEditDraft.updateTask(d, mfgId, taskId)(change))
    val dependencyChoices: Signal[List[(String, String)]] =
      siblings.combineWith(taskNames).map { (rows, names) =>
        rows
          .filter(row => row.id != taskId && row.templateTaskId != templateId)
          .map(row => row.templateTaskId.toString -> names(row.templateTaskId))
          .distinctBy(_._1)
      }
    val code = draft.now().mfgs.find(_.id == mfgId).fold("")(_.code)
    div(
      cls := "space-y-2 rounded-md border border-slate-200 bg-slate-50/60 p-3",
      div(
        cls := "flex items-start justify-between gap-3",
        div(
          cls := "min-w-0",
          div(cls := "text-sm font-medium text-slate-800", child.text <-- taskNames.map(_(templateId))),
          div(cls := "text-xs text-slate-500", child.text <-- taskSignal.map(row => OrderStatus.label(row.server.status))),
        ),
        button(
          tpe := "button",
          cls := s"$btnDanger min-h-10 shrink-0 justify-center md:min-h-0",
          aria.label <-- taskNames.map(names => s"Rimuovi il task ${names(templateId)}"),
          title := "Rimuovi task",
          disabled <-- onlyTask.combineWith(structuralDisabled).map(_ || _),
          "✕",
          onClick --> (_ => pendingRemoval.set(Some(PendingRemoval(mfgId, code, Some((taskId, templateId)))))),
        ),
      ),
      div(
        cls := "grid grid-cols-2 gap-3 sm:grid-cols-[minmax(0,1fr)_7rem_7rem] sm:items-start",
        div(
          cls := "col-span-2 sm:col-span-1",
          Components.field(FieldSpec("Dipendente", OrderEditDraft.domId(field(TaskPart.Employee))))(bind =>
            selectInput(taskSignal.map(_.current.employeeId), Observer[String](v => set(_.copy(employeeId = v))), deps.employeeOptions)
              .amend(bind),
          ),
        ),
        Components.field(spec("Previste (h:mm)", field(TaskPart.Expected), true))(bind =>
          textInput(
            taskSignal.map(_.current.expected),
            Observer[String](v => draft.update(OrderEditDraft.setExpected(_, mfgId, taskId, v))),
            "1:35",
          ).amend(bind),
        ),
        Components.field(spec("Fatte (h:mm)", field(TaskPart.Completed), true))(bind =>
          textInput(taskSignal.map(_.current.completed), Observer[String](v => set(_.copy(completed = v))), "1:35").amend(bind),
        ),
      ),
      div(
        idAttr := OrderEditDraft.domId(field(TaskPart.Dependencies)),
        checkboxChips(
          "Dipende da",
          dependencyChoices,
          taskSignal.map(_.current.dependsOn),
          (id, checked) => set(s => s.copy(dependsOn = if checked then s.dependsOn + id else s.dependsOn - id)),
        ),
      ),
    )
  end renderTaskRow

  def addTaskRow(adding: AddingTask): HtmlElement =
    val ids = newTaskIds(adding.mfgId)
    val raw = adding.draft.state.signal.combineWith(draft.signal).map { (state, d) =>
      OrderEditDraft.newTaskIssues(state, d.mfgs.find(_.id == adding.mfgId).fold(Set.empty[UUID])(_.tasks.map(_.templateTaskId).toSet))
    }
    def rawOf(field: TaskField): Signal[Option[String]] = raw.map(_.collectFirst { case (f, message) if f == field => message }).distinct
    div(
      cls := "space-y-3 rounded-md border border-sky-200 bg-sky-50/40 p-3",
      subheading("Nuovo task"),
      div(
        cls := "grid grid-cols-1 gap-3 sm:grid-cols-[minmax(0,1fr)_12rem_7rem] sm:items-start",
        OrderMfgDraftCard.taskInputs(
          adding.draft,
          ids,
          adding.touch,
          rawOf(TaskField.Task),
          rawOf(TaskField.Duration),
          cardContext.taskOptions,
          deps.employeeOptions,
          id => tasksById.now().get(id),
          () => draft.now().mfgs.find(_.id == adding.mfgId).fold(1)(_.quantity),
        ),
      ),
      div(
        cls := "flex flex-col-reverse gap-2 sm:flex-row sm:items-center sm:justify-end",
        p(cls := "text-xs text-slate-500 sm:mr-auto", "Il task viene aggiunto subito all'ordine salvato."),
        button(
          tpe := "button",
          cls := s"$btnGhost min-h-10 justify-center md:min-h-0",
          "Annulla",
          onClick --> (_ => closeAddTask(adding.mfgId)),
        ),
        button(
          tpe := "button",
          cls := s"$btnSmall min-h-10 justify-center md:min-h-0",
          disabled <-- structuralDisabled,
          child.text <-- busy.signal.map(isBusy => if isBusy then "Aggiunta…" else "Aggiungi task"),
          onClick --> (_ => submitAddTask(adding)),
        ),
      ),
    )
  end addTaskRow

  def savedSummary(rowSignal: Signal[MfgRow], position: Signal[Int], hasIssues: Signal[Boolean]): HtmlElement =
    div(
      cls := "flex flex-wrap items-center gap-x-3 gap-y-1",
      span(cls := "text-sm font-semibold tabular-nums text-slate-400", child.text <-- position.map(n => s"#$n")),
      span(cls := "min-w-0 truncate text-sm font-medium text-slate-800", child.text <-- rowSignal.map(row => mfgTitle(row.server))),
      child.maybe <-- rowSignal.map(_.shownQuantity).distinct.map(OrderFormView.quantityBadge),
      span(
        cls := "text-xs tabular-nums text-slate-500",
        child.text <-- rowSignal.map(row =>
          OrderEditDraft
            .provisionalTotals(row)
            .fold(OrderCreateModel.totalsText(mfgTotals(row.server)))(totals => s"≈ ${OrderCreateModel.totalsText(totals)}"),
        ),
        title <-- rowSignal.map(row => if row.targetQuantity.isDefined then provisionalTitle else ""),
      ),
      span(
        cls := "text-xs text-slate-500",
        child.text <-- rowSignal.map(row => DayText.short(row.current.deadline)).map(day => if day.isEmpty then "" else s"entro $day"),
      ),
      child <-- rowSignal.map(_.server.status).distinct.map(statusBadge),
      child.maybe <-- rowSignal.map(OrderEditDraft.isMfgDirty).distinct.map(Option.when(_)(dirtyDot)),
      child.maybe <-- hasIssues.map(Option.when(_)(statusIcon(1))),
    )

  def renderSaved(mfgId: UUID, rowSignal: Signal[MfgRow]): HtmlElement =
    def field(part: MfgPart): EditField = EditField.Mfg(mfgId, part)
    def set(change: OrderEditDraft.MfgValues => OrderEditDraft.MfgValues): Unit =
      draft.update(d => OrderEditDraft.updateMfg(d, mfgId)(change))
    val position = draft.signal.map(_.mfgs.indexWhere(_.id == mfgId) + 1).distinct
    val hasIssues = issues
      .map(_.exists(_.field.card.contains(mfgId)))
      .combineWith(touch.submittedSignal)
      .map(_ && _)
      .distinct
    val tasksSignal = rowSignal.map(_.tasks)
    val onlyTask = tasksSignal.map(_.size <= 1).distinct
    val dependencyChoices: Signal[List[(String, String)]] =
      draft.signal.map(_.mfgs.filter(_.id != mfgId).map(other => other.id.toString -> other.code)).distinct
    val codeNow = () => draft.now().mfgs.find(_.id == mfgId).fold("")(_.code)
    accordionCard(
      panelId(mfgId),
      savedOpen.signal.map(_.contains(mfgId)),
      () => toggleSaved(mfgId),
      savedSummary(rowSignal, position, hasIssues),
      emptyMod,
      hasIssues,
    )(
      div(
        cls := "space-y-5",
        div(
          cls := OrderFormView.headerGridCls,
          Components.field(FieldSpec("Descrizione", OrderEditDraft.domId(field(MfgPart.Description))))(bind =>
            textInput(rowSignal.map(_.current.description), Observer[String](v => set(_.copy(description = v))), "Opzionale").amend(bind),
          ),
          div(
            Components.field(spec("Deadline lavorazione", field(MfgPart.Deadline), true))(bind =>
              textInput(rowSignal.map(_.current.deadline), Observer[String](v => set(_.copy(deadline = v))), "", "date").amend(bind),
            ),
            child.maybe <-- rowSignal
              .map(_.current.deadline)
              .combineWith(draft.signal.map(_.header.delivery))
              .map(OrderEditDraft.isAfterDelivery)
              .distinct
              .map(late => Option.when(late)(div(cls := "mt-1 rounded-md bg-amber-50 px-2 py-1 text-xs text-amber-800", lateMfgDeadlineText))),
          ),
          OrderMfgDraftCard.labelled(
            "Stato",
            segmented(
              rowSignal.map(_.current.status),
              Observer[String](v => set(_.copy(status = v))),
              mfgStatusOptions,
              List(aria.label := "Stato lavorazione", idAttr := OrderEditDraft.domId(field(MfgPart.Status))),
            ),
          ),
          Components.field(FieldSpec("Dipendente preferito", OrderEditDraft.domId(field(MfgPart.Employee))))(bind =>
            selectInput(rowSignal.map(_.current.employeeId), Observer[String](v => set(_.copy(employeeId = v))), deps.employeeOptions)
              .amend(bind),
          ),
          div(
            cls := "sm:col-span-2",
            // A completed manufacturing has already unloaded its materials: its ×N is read-only (the server rejects a change too).
            child <-- rowSignal.map(_.server.status == "completed").distinct.map { completed =>
              if completed then
                Components.field(
                  FieldSpec(
                    "Quantità (×N)",
                    OrderEditDraft.domId(field(MfgPart.Quantity)),
                    hintText = Some("Lavorazione completata: quantità non modificabile"),
                  ),
                )(bind =>
                  textInput(rowSignal.map(_.current.quantity), Observer.empty, "1")
                    .amend(bind, cls := "cursor-not-allowed bg-slate-100 text-slate-500 sm:max-w-32", disabled := true),
                )
              else
                Components.field(
                  touch.spec(
                    "Quantità (×N)",
                    OrderEditDraft.domId(field(MfgPart.Quantity)),
                    true,
                    "Quante volte si esegue la lavorazione: al salvataggio ore previste e materiali si ricalcolano in proporzione",
                    rawFor(field(MfgPart.Quantity)),
                  ),
                )(bind =>
                  textInput(rowSignal.map(_.current.quantity), Observer[String](v => draft.update(OrderEditDraft.setQuantity(_, mfgId, v))), "1")
                    .amend(bind, cls := "sm:max-w-32", inputMode := "numeric", maxLength := 3),
                )
            },
            // A live region always mounted, so screen readers announce the preview as it appears and changes.
            div(
              role := "status",
              child.maybe <-- rowSignal.combineWith(taskNames).map(OrderEditDraft.rescalePreview).distinct.map(_.map(rescalePreviewBox)),
            ),
          ),
        ),
        div(
          idAttr := OrderEditDraft.domId(field(MfgPart.Dependencies)),
          checkboxChips(
            "Dipende da",
            dependencyChoices,
            rowSignal.map(_.current.dependsOn),
            (id, checked) => set(s => s.copy(dependsOn = if checked then s.dependsOn + id else s.dependsOn - id)),
          ),
        ),
        div(
          cls := "space-y-2",
          subheading("Task"),
          div(
            cls := "space-y-2",
            children <-- tasksSignal.split(_.id)((_, initialRow, taskSignal) => renderTaskRow(mfgId, initialRow, taskSignal, tasksSignal, onlyTask)),
          ),
          child.maybe <-- onlyTask.map(Option.when(_)(hint("Una lavorazione deve avere almeno un task: per toglierlo aggiungine prima un altro."))),
          child <-- addingTask.signal.map(_.filter(_.mfgId == mfgId)).distinctByFn((a, b) => a.map(_.draft.key) == b.map(_.draft.key)).map {
            case Some(adding) => addTaskRow(adding)
            case None =>
              button(
                idAttr := addTaskId(mfgId),
                tpe := "button",
                cls := s"$btnSmall min-h-10 md:min-h-0",
                disabled <-- gone,
                "+ Task",
                onClick --> (_ => openAddTask(mfgId)),
              )
          },
        ),
        MaterialsEditor.savedEditor(
          rowSignal.map(_.server.materials).distinct,
          rowSignal.map(_.materials),
          change => draft.update(d => OrderEditDraft.updateMaterials(d, mfgId)(change)),
          () => nextKey(),
          Observer[MaterialDrafts.Context](context => materialContexts.update(_.updated(mfgId, context))),
          OrderEditDraft.domId(field(MfgPart.Materials)),
          rowSignal.map(_.server.status == "completed"),
          // A completed manufacturing has already unloaded its materials: no warning.
          rowSignal.map(_.needsStock).distinct.flatMapSwitch(needs => if needs then stockWarnings else Signal.fromValue(Map.empty)),
        ),
        cardError(s"s-$mfgId"),
        div(
          cls := "flex flex-col gap-2 border-t border-slate-100 pt-3 sm:flex-row sm:items-center sm:justify-end",
          child <-- draft.signal.map(_.mfgs.size > 1).distinct.map { removable =>
            if removable then
              button(
                tpe := "button",
                cls := s"$btnDanger min-h-10 justify-center md:min-h-0",
                disabled <-- structuralDisabled,
                "Rimuovi lavorazione",
                onClick --> (_ => pendingRemoval.set(Some(PendingRemoval(mfgId, codeNow(), None)))),
              )
            else p(cls := "text-xs text-slate-500", "L'ordine deve avere almeno una lavorazione.")
          },
        ),
      ),
    )
  end renderSaved

  // ---- Read-only (Detail) ------------------------------------------------------------------------

  def renderDetailMfg(m: ManufacturingResponse, index: Int, order: OrderResponse): HtmlElement =
    val dependsOn = order.dependencies
      .find(_.manufacturingId == m.id)
      .fold(List.empty[UUID])(_.dependsOn)
      .flatMap(id => order.manufacturings.find(_.id == id).map(_.code))
    accordionCard(
      panelId(m.id),
      savedOpen.signal.map(_.contains(m.id)),
      () => toggleSaved(m.id),
      div(
        cls := "flex flex-wrap items-center gap-x-3 gap-y-1",
        span(cls := "text-sm font-semibold tabular-nums text-slate-400", s"#${index + 1}"),
        span(cls := "min-w-0 truncate text-sm font-medium text-slate-800", mfgTitle(m)),
        OrderFormView.quantityBadge(m.quantity),
        span(cls := "text-xs tabular-nums text-slate-500", OrderCreateModel.totalsText(mfgTotals(m))),
        span(cls := "text-xs text-slate-500", s"entro ${DayText.short(DayText.dayOf(m.completionDate))}"),
        statusBadge(m.status),
      ),
      emptyMod,
      Signal.fromValue(false),
    )(
      div(
        cls := "space-y-5",
        div(
          cls := OrderFormView.headerGridCls,
          readField("Descrizione", orDash(m.description.getOrElse(""))),
          readField("Deadline lavorazione", Formats.date(m.completionDate)),
          readField("Stato", statusBadge(m.status)),
          readField("Dipendente preferito", child.text <-- employeeLabel.map(_(m.preferredEmployeeId.fold("")(_.toString)))),
          readField("Dipende da", if dependsOn.isEmpty then "—" else dependsOn.mkString(", ")),
        ),
        div(
          cls := "space-y-2",
          subheading("Task"),
          div(
            cls := "divide-y divide-slate-100 rounded-md border border-slate-200",
            m.tasks.map { t =>
              div(
                cls := "flex flex-col gap-1 px-3 py-2 text-sm sm:flex-row sm:items-center sm:justify-between",
                div(cls := "text-slate-700", child.text <-- taskNames.map(_(t.taskId))),
                div(
                  cls := "text-xs text-slate-500",
                  child.text <-- employeeLabel.map { names =>
                    val employee = t.preferredEmployeeId.fold("")(id => s" · ${names(id.toString)}")
                    s"${Formats.duration(t.expectedMinutes)}h previste · ${Formats.duration(t.completedMinutes.getOrElse(0))}h fatte · ${OrderStatus
                        .label(t.status)}$employee"
                  },
                ),
              )
            },
          ),
        ),
        MaterialsEditor.linesView(m),
      ),
    )
  end renderDetailMfg
end OrderEditCards

private[ui] object OrderEditCards:
  /** Manufacturing lifecycle statuses selectable when editing: backend value -> label. */
  private val mfgStatusOptions =
    List("not_started" -> "Non iniziata", "in_progress" -> "In corso", "paused" -> "In pausa", "completed" -> "Completata")

  private[ui] def mfgTitle(m: ManufacturingResponse): String = m.description.filter(_.trim.nn.nonEmpty).fold(m.code)(d => s"${m.code} · $d")

  private[ui] def mfgTotals(m: ManufacturingResponse): OrderDrafts.MfgTotals =
    OrderDrafts.MfgTotals(m.tasks.size, m.tasks.map(_.expectedMinutes).sum, m.materialsCost)

  /** Tooltip of totals shown as provisional ("≈") while a new ×N is unsaved. */
  private val provisionalTitle = "Valori stimati con la nuova quantità: diventano definitivi al salvataggio"

  /** Warning under a manufacturing deadline that falls after the customer delivery. */
  private val lateMfgDeadlineText = "La deadline della lavorazione è successiva alla consegna cliente: verifica le date."

  /** One "label before → after" line of the rescale preview, with the value typed by hand (saved in its place) when there is one. */
  private def rescaleLine(item: OrderEditDraft.RescaleItem): HtmlElement =
    li(
      cls := "flex flex-wrap items-baseline gap-x-2",
      span(cls := "min-w-0 truncate font-medium", item.label),
      span(cls := "tabular-nums", s"${item.before} → ${item.after}"),
      item.typed.map(typed => span(cls := "text-sky-700", s"(inserite a mano: $typed, salvate così)")),
    )

  /**
   * What a new ×N rescales on save, shown under the ×N field (inside a live region): "Ore previste" per task, "Materiali" per line (or why they are
   * not rescaled), then the open tasks whose hours done would exceed the new planned hours.
   */
  private def rescalePreviewBox(preview: OrderEditDraft.RescalePreview): HtmlElement =
    def group(title: String, content: Modifier[HtmlElement]): HtmlElement =
      div(div(cls := "font-semibold", title), content)
    val materials =
      if preview.materialsTyped then Some(group("Materiali", p("Modificati a mano: non vengono ricalcolati, si salvano come inseriti.")))
      else Option.when(preview.materials.nonEmpty)(group("Materiali", ul(cls := "space-y-0.5", preview.materials.map(rescaleLine))))
    div(
      cls := "mt-2 space-y-2 rounded-md border border-sky-200 bg-sky-50 px-3 py-2 text-xs text-sky-900",
      p(cls := "text-sky-800", "Al salvataggio cambia così:"),
      Option.when(preview.hours.nonEmpty)(group("Ore previste", ul(cls := "space-y-0.5", preview.hours.map(rescaleLine)))),
      materials,
      Option.when(preview.overruns.nonEmpty)(
        div(
          cls := "rounded-md bg-amber-50 px-2 py-1 text-amber-800",
          ul(
            cls := "space-y-0.5",
            preview.overruns.map(o => li(s"${o.label}: già svolte ${o.done}, oltre le nuove previste ${o.planned}")),
          ),
        ),
      ),
    )
  end rescalePreviewBox

  private val dirtyDot: HtmlElement =
    span(cls := "text-xs font-medium text-amber-700", span(aria.hidden := true, "● "), "non salvata")
end OrderEditCards
