package io.gitbub.nicolasfara.rstmanager.ui

import io.github.nicolasfara.rstmanager.api.Dtos.*

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.ui.Components.*
import io.gitbub.nicolasfara.rstmanager.ui.OrderEditCards.{ mfgTitle, mfgTotals }
import io.gitbub.nicolasfara.rstmanager.ui.OrderEditDraft.{ EditField, HeaderPart }
import io.gitbub.nicolasfara.rstmanager.ui.OrderEditState.PendingRemoval

/**
 * The "Modifica ordine" and "Dettaglio ordine" pages: the same sections, cards and sidebar as "Nuovo ordine" ([[OrderCreateView]]).
 *
 * Edit splits the operations by kind, and says so in the UI. Values (header fields, manufacturing and task fields, materials) are a page draft
 * ([[OrderEditDraft]]) saved by one "Salva modifiche", which sends only what changed. Structure (add or remove a manufacturing or a task) is applied
 * at once by an explicit button or after a confirmation; its response is merged into the draft ([[OrderEditDraft.rebase]]), so unsaved values
 * survive. Detail shows the same page read-only.
 */
object OrderEditView:

  /** The banner of a failed save. */
  val submitErrorId = "oe-submit-error"

  /** The "+ Da catalogo" button of the edit page. */
  val addMfgId = "oe-add-mfg"

  /** «Ordine consegnato: in sola lettura. …» for a status that is not editable, «Accesso in sola lettura.» for a Viewer. */
  private def readOnlyReason(order: OrderResponse): String =
    if OrderStatus.isEditable(order.status) then "Accesso in sola lettura."
    else s"Ordine ${OrderStatus.label(order.status).toLowerCase}: in sola lettura. Solo gli ordini in corso o sospesi sono modificabili."

  /** The page of `initial`: editable (`Edit`) or read-only (`Detail`); `onExit` goes back to the orders list. */
  def apply(deps: OrderFormView.Deps, initial: OrderResponse, editable: Boolean, onExit: () => Unit): HtmlElement =
    val state = OrderEditState(deps, initial, editable, onExit)
    import state.{ deps as _, editable as _, initial as _, * }
    val cards = OrderEditCards(state)
    import cards.*

    // ---- Sections ----------------------------------------------------------------------------------

    val headerIssueCount = issues.map(_.count(_.field.card.isEmpty))
    val mfgIssueCount = issues.map(_.count(_.field.card.isDefined))

    def countStatus(count: Signal[Int]): Signal[SectionStatus] =
      if !editable then Signal.fromValue(SectionStatus.Neutral)
      else
        count.combineWith(touch.submittedSignal).map((n, attempted) => if n > 0 && attempted then SectionStatus.Pending(n) else SectionStatus.Neutral)

    val customerName = OrderFormView.customerName(deps, Signal.fromValue(initial.customerId.toString))

    val fixedFields = List(
      readField("Numero ordine", number),
      readField("Cliente", child.text <-- customerName),
      readField("Data creazione", Formats.date(initial.creationDate)),
    )

    def setHeader(change: OrderEditDraft.HeaderValues => OrderEditDraft.HeaderValues): Unit =
      draft.update(d => OrderEditDraft.updateHeader(d)(change))

    val headerSection =
      if editable then
        val deadline = draft.signal.map(_.header.deadline)
        val delivery = draft.signal.map(_.header.delivery.trim.nn)
        formSection(1, "Testata", "Consegna, priorità, deadline e descrizione dell'ordine.", countStatus(headerIssueCount))(
          div(
            cls := OrderFormView.headerGridCls,
            fixedFields,
            p(cls := "text-xs text-slate-500 sm:col-span-2", "Numero, cliente e data creazione non sono modificabili."),
          ),
          div(
            cls := s"${OrderFormView.headerGridCls} border-t border-slate-100 pt-4",
            div(
              Components.field(spec("Consegna cliente", EditField.Header(HeaderPart.Delivery), true))(bind =>
                textInput(draft.signal.map(_.header.delivery), Observer[String](v => draft.update(OrderEditDraft.setDelivery(_, v))), "", "date")
                  .amend(bind),
              ),
              child.maybe <-- draft.signal.map(OrderEditDraft.deadlineMovedWithDelivery).distinct.map {
                _.map(day => div(cls := "mt-2", infoNote(s"Deadline fine lavorazione spostata anch'essa al ${DayText.long(day)}")))
              },
            ),
            OrderFormView.deadlineField(
              touch.spec(
                "Deadline fine lavorazione",
                OrderEditDraft.domId(EditField.Header(HeaderPart.Deadline)),
                true,
                s"Proposta: ${OrderDrafts.deadlineLeadDays} giorni prima della consegna",
                rawFor(EditField.Header(HeaderPart.Deadline)),
              ),
              bind => textInput(deadline, Observer[String](v => draft.update(OrderEditDraft.setDeadline(_, v))), "", "date").amend(bind),
              deadline
                .combineWith(delivery)
                .map((day, deliveryDay) => deliveryDay.nonEmpty && day.trim.nn != OrderDrafts.proposedDeadline(deliveryDay)),
              () => draft.update(OrderEditDraft.useProposedDeadline),
              deadline.combineWith(delivery).map((day, deliveryDay) => day.trim.nn.nonEmpty && deliveryDay.nonEmpty && day.trim.nn > deliveryDay),
            ),
            OrderFormView.priorityField(
              draft.signal.map(_.header.priority),
              Observer[String](v => setHeader(_.copy(priority = v))),
              OrderEditDraft.domId(EditField.Header(HeaderPart.Priority)),
            ),
            OrderFormView.descriptionField(
              draft.signal.map(_.header.description),
              Observer[String](v => setHeader(_.copy(description = v))),
              OrderEditDraft.domId(EditField.Header(HeaderPart.Description)),
            ),
          ),
          // The manufacturing deadlines do not move with the delivery: point out the ones now after it.
          child.maybe <-- draft.signal.map(OrderEditDraft.mfgsAfterNewDelivery).distinct.map { codes =>
            Option.when(codes.nonEmpty)(
              warningNote(
                s"${if codes.size == 1 then "La lavorazione" else "Le lavorazioni"} ${codes.mkString(", ")} " +
                  s"${if codes.size == 1 then "ha" else "hanno"} una deadline successiva alla nuova consegna cliente: verifica le date.",
              ),
            )
          },
        )
      else
        formSection(1, "Testata", "Dati dell'ordine.", countStatus(headerIssueCount))(
          div(
            cls := OrderFormView.headerGridCls,
            fixedFields,
            readField("Consegna cliente", Formats.date(initial.deliveryDate)),
            readField("Deadline fine lavorazione", initial.promisedDeliveryDate.fold("—")(Formats.date)),
            readField("Priorità", OrderFormView.priorityBadge(initial.priority)),
            readField("Costo materiali", WarehouseFormats.formatEuro(initial.materialsCost)),
            div(cls := "sm:col-span-2", readField("Descrizione ordine", orDash(initial.description.getOrElse("")))),
          ),
        )

    val addButtons =
      div(
        cls := "flex flex-wrap items-center gap-2",
        button(
          idAttr := addMfgId,
          tpe := "button",
          cls := s"$btnGhost min-h-10 md:min-h-0",
          disabled <-- gone,
          "+ Da catalogo",
          onClick --> (_ => addNew("catalog")),
        ),
        button(tpe := "button", cls := s"$btnGhost min-h-10 md:min-h-0", disabled <-- gone, "+ Personalizzata", onClick --> (_ => addNew("custom"))),
      )

    val mfgsSection =
      if editable then
        formSection(
          2,
          "Lavorazioni",
          "Apri una scheda per modificarla. Le modifiche ai valori si salvano con «Salva modifiche»; aggiunte e rimozioni si applicano subito.",
          countStatus(mfgIssueCount),
        )(
          div(cls := "space-y-3", children <-- draft.signal.map(_.mfgs).split(_.id)((id, _, rowSignal) => renderSaved(id, rowSignal))),
          div(cls := "space-y-3 empty:hidden", children <-- newMfgs.signal.split(_.key)((_, initialDraft, _) => renderNew(initialDraft))),
          addButtons,
        )
      else
        formSection(2, "Lavorazioni", "Apri una scheda per vederne task e materiali.", countStatus(mfgIssueCount))(
          div(cls := "space-y-3", initial.manufacturings.zipWithIndex.map((m, index) => renderDetailMfg(m, index, initial))),
        )

    val recap =
      div(
        child <-- draft.signal.map(_.order).distinct.map { order =>
          OrderFormView.recapList(
            order.manufacturings.map(m =>
              OrderFormView.RecapItem(
                mfgTitle(m),
                OrderCreateModel.totalsText(mfgTotals(m)),
                DayText.short(DayText.dayOf(m.completionDate)),
                m.quantity,
              ),
            ),
          )
        },
        OrderFormView.recapTotal(draft.signal.map { d =>
          val each = d.order.manufacturings.map(mfgTotals)
          OrderCreateModel.totalsText(OrderDrafts.MfgTotals(each.map(_.tasks).sum, each.map(_.minutes).sum, d.order.materialsCost))
        }),
      )

    val emphasized: Signal[OrderEditDraft.Issue => Boolean] = touch.submittedSignal.map(attempted => _ => attempted)

    def changesBlock: HtmlElement =
      div(
        cls := "space-y-2",
        div(
          cls := subheadingCls,
          child.text <-- changes.map(list => if list.isEmpty then "Modifiche da salvare" else s"Modifiche da salvare (${list.size})"),
        ),
        changeList(changes, _.label, change => reveal(change.field)),
      )

    def issuesBlock: Modifier[HtmlElement] =
      child.maybe <-- issues.map(_.nonEmpty).distinct.map { any =>
        Option.when(any)(
          div(
            cls := "space-y-2",
            div(cls := subheadingCls, child.text <-- issues.map(list => s"Da correggere (${list.size})")),
            issueList(issues, _.text, emphasized, issue => reveal(issue.field)),
          ),
        )
      }

    val confirmSection =
      if editable then
        formSection(3, "Riepilogo e conferma", "Controlla le modifiche e salvale.", countStatus(issues.map(_.size)))(
          recap,
          child.maybe <-- stockWarningList.map(list => OrderFormView.stockWarningsBox(list, stockFootnote).map(box => div(cls := "mt-3", box))),
          div(cls := "space-y-4 lg:hidden", changesBlock, issuesBlock),
          RegistryPage.submitError(submitError.signal, submitErrorId),
          div(
            cls := "flex justify-end border-t border-slate-100 pt-3 lg:hidden",
            button(tpe := "button", cls := s"$btnGhost min-h-10 justify-center", "Annulla", onClick --> (_ => requestLeave())),
          ),
        )
      else formSection(3, "Riepilogo", "Lavorazioni e totali dell'ordine.", countStatus(Signal.fromValue(0)))(recap)

    // ---- Sidebar & mobile bar ----------------------------------------------------------------------

    // The order totals (planned minutes, materials cost) shown in the summary: the provisional ones while a new ×N is unsaved, computed once per change.
    val orderTotals: Signal[(Int, String)] = draft.signal.map { d =>
      OrderEditDraft.provisionalOrderTotals(d).getOrElse((d.order.manufacturings.flatMap(_.tasks).map(_.expectedMinutes).sum, d.order.materialsCost))
    }

    val summary = OrderFormView.Summary(
      Signal.fromValue(number),
      customerName,
      draft.signal.map(d => orDash(DayText.long(d.header.delivery))),
      draft.signal.map(d => orDash(DayText.long(d.header.deadline))),
      draft.signal.map(d => OrderFormView.priorityLabel(d.header.priority)),
      draft.signal.map(_.order.manufacturings.size),
      orderTotals.map(_._1),
      orderTotals.map(_._2),
      draft.signal.map(_.mfgs.exists(_.targetQuantity.isDefined)).distinct,
    )

    // Asked for this order alone: the list behind this page holds one page of the orders, so an order it lacks is not a deleted one.
    val missing: Signal[Boolean] = loadable(AppBus.ordersTicks)(() => ApiClient.getOrder(orderId)).map {
      case Some(Left(error)) => error.code == "not-found"
      case _ => false
    }
    val goneReason =
      s"L'ordine «$number» non esiste più: potrebbe essere stato eliminato da un altro utente. Le modifiche non possono essere salvate."

    val blocked: Signal[Option[String]] =
      gone.combineWith(busy.signal, saving.signal).map { (isGone, isBusy, isSaving) =>
        if isGone then Some("L'ordine non esiste più.")
        else Option.when(isBusy && !isSaving)("Attendi il completamento dell'operazione in corso.")
      }

    val sidebar =
      if editable then
        OrderFormView.sidebar(summary)(
          child.maybe <-- stockWarningList.map(list =>
            OrderFormView.stockWarningsBox(list, stockFootnote).map(box => div(cls := "border-t border-slate-100 pt-3", box)),
          ),
          div(cls := "space-y-4 border-t border-slate-100 pt-3", changesBlock, issuesBlock),
          formActions("Salva modifiche", "Salvataggio…", saving.signal, blocked, Some(() => requestLeave()), () => save()),
        )
      else OrderFormView.sidebar(summary)()

    val mobileBar =
      mobileSubmitBar(
        child <-- changes.map(_.headOption).combineWith(changes.map(_.size)).distinct.map { (first, count) =>
          first match
            case None => span(cls := "text-slate-500", "Nessuna modifica")
            case Some(change) =>
              button(
                tpe := "button",
                cls := "min-h-10 truncate text-left font-medium text-amber-700 underline-offset-2 hover:underline",
                aria.label := s"$count modifiche da salvare: vai alla prima",
                if count == 1 then "● 1 modifica" else s"● $count modifiche",
                onClick --> (_ => reveal(change.field)),
              )
        },
        issueBadge(issues.map(_.size).distinct, () => currentIssues().headOption.foreach(issue => reveal(issue.field))),
        "Salva modifiche",
        "Salvataggio…",
        saving.signal,
        saving.signal.combineWith(blocked).map((isSaving, reason) => isSaving || reason.isDefined),
        () => save(),
      )

    // ---- Dialogs -----------------------------------------------------------------------------------

    val leaveDialog =
      confirmDialog(
        leaveOpen.signal,
        Signal.fromValue(DraftGuard.discardTitle(Some(number), "")),
        Signal.fromValue("Le modifiche non salvate andranno perse. Le lavorazioni e i task già aggiunti o rimossi restano applicati all'ordine."),
        "Abbandona",
        "Continua a modificare",
        DialogTone.Danger,
        () => leaveOpen.set(false),
        () =>
          leaveOpen.set(false)
          onExit(),
      )

    val removalDialog =
      confirmDialog(
        pendingRemoval.signal.map(_.isDefined),
        pendingRemoval.signal.combineWith(taskNames).map {
          case (Some(PendingRemoval(_, code, Some((_, templateId)))), names) => s"Rimuovere il task «${names(templateId)}» da «$code»?"
          case (Some(removal), _) => s"Rimuovere la lavorazione «${removal.mfgCode}»?"
          case (None, _) => ""
        },
        Signal.fromValue("La rimozione viene applicata subito all'ordine salvato e non è reversibile."),
        "Rimuovi",
        DialogTone.Danger,
        () => pendingRemoval.set(None),
        () =>
          val removal = pendingRemoval.now()
          pendingRemoval.set(None)
          removal.foreach(confirmRemoval),
      )

    val discardNewDialog =
      confirmDialog(
        removingNew.signal.map(_.isDefined),
        removingNew.signal.combineWith(newSnapshots, catalogs.signal).map { (pending, list, templates) =>
          val label = pending
            .flatMap(key => list.find(_.key == key))
            .map(s => OrderCreateModel.mfgLabel(s.core, OrderMfgDraftCard.catalogLookup(templates)))
            .getOrElse("")
          if label.isEmpty then "Scartare la nuova lavorazione?" else s"Scartare la nuova lavorazione «$label»?"
        },
        Signal.fromValue("La lavorazione non è stata aggiunta all'ordine: i dati inseriti andranno persi."),
        "Scarta",
        "Continua a modificare",
        DialogTone.Danger,
        () => removingNew.set(None),
        () =>
          val pending = removingNew.now()
          removingNew.set(None)
          pending.foreach(removeNew),
      )

    val main = div(cls := "space-y-6", headerSection, mfgsSection, confirmSection)
    val notes: Modifier[HtmlElement] =
      if editable then child.maybe <-- gone.map(Option.when(_)(warningNote(goneReason)))
      else infoNote(readOnlyReason(initial))

    formPage(
      PageHeader(
        OrderFormView.backLabel,
        () => requestLeave(),
        Signal.fromValue(s"${if editable then "Modifica" else "Dettaglio"} ordine $number"),
        context = List("Ordini", number),
        status = List(
          child <-- draft.signal.map(_.order.status).distinct.map(statusBadge),
          child <-- draft.signal.map(_.order.priority).distinct.map(OrderFormView.priorityBadge),
        ),
        notes = notes,
        requiredLegend = editable,
        initialFocus = PageFocus.Title,
      ),
    )(
      DraftGuard.trackGone(missing, goneFlag)(() => ()),
      mirrors.bind,
      if editable then
        List(
          NavigationGuard.guard(DraftGuard.discardTitle(Some(number), ""), "Le modifiche non salvate all'ordine andranno perse.", () => isDirty()),
          summaryLayout(main, sidebar, mobileBar),
          leaveDialog,
          removalDialog,
          discardNewDialog,
        )
      else List(summaryLayout(main, sidebar)),
    )
  end apply
end OrderEditView
