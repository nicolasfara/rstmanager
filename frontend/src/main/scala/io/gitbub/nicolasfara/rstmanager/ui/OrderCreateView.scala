package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global

import io.github.nicolasfara.rstmanager.api.Dtos.*

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.auth.{ AuthService, Role }
import io.gitbub.nicolasfara.rstmanager.ui.Components.*
import io.gitbub.nicolasfara.rstmanager.ui.OrderDrafts.{
  HeaderField,
  HeaderState,
  Issue,
  IssueTarget,
  MfgCoreState,
  MfgField,
  MfgSnapshot,
  TaskField,
}

/**
 * Pure, DOM-free helpers of the "Nuovo ordine" page: the stable DOM ids the issues point to, the inline form of an issue message, and the labels of
 * the manufacturing cards. Kept apart from [[OrderCreateView]] so they can be unit-tested.
 */
private[ui] object OrderCreateModel:

  /** The "+ Da catalogo" button, target of the "no manufacturings" issue. */
  val addMfgId = "oc-add-mfg"

  /** The banner of a failed creation request. */
  val submitErrorId = "oc-submit-error"

  def headerId(field: HeaderField): String = field match
    case HeaderField.Customer => "oc-customer"
    case HeaderField.CreationDate => "oc-creation"
    case HeaderField.DeliveryDate => "oc-delivery"
    case HeaderField.WorkDeadline => "oc-deadline"

  /** The DOM ids of the manufacturing cards of the page. */
  val cardIds: OrderMfgDraftCard.Ids = OrderMfgDraftCard.Ids("oc")

  def mfgFieldId(key: Int, field: MfgField): String = cardIds.mfgField(key, field)

  /** Id of a field of the task row with draft key `taskKey` (stable across removals, unlike the row index). */
  def taskFieldId(key: Int, taskKey: Int, field: TaskField): String = cardIds.taskField(key, taskKey, field)

  /**
   * The DOM id an issue points to. A task issue carries the row index, resolved to the row's draft key by `taskKeyAt(mfgKey, index)`; when the row is
   * gone it falls back to the task list of the manufacturing.
   */
  def domId(target: IssueTarget, taskKeyAt: (Int, Int) => Option[Int]): String = cardIds.domId(target, taskKeyAt, headerId, addMfgId)

  /** The manufacturing draft key an issue belongs to, if any. */
  def mfgKeyOf(target: IssueTarget): Option[Int] = target match
    case IssueTarget.Manufacturing(key, _) => Some(key)
    case IssueTarget.Task(key, _, _) => Some(key)
    case _ => None

  def isHeader(target: IssueTarget): Boolean = target match
    case IssueTarget.Header(_) => true
    case _ => false

  /**
   * An issue message as shown under its field: without the "Lavorazione n, task m:" context (the field already sits there), capitalized. Header
   * messages carry no such prefix and are returned unchanged.
   */
  def inlineMessage(message: String): String =
    val separator = message.indexOf(": ")
    val body = if separator < 0 then message else message.substring(separator + 2).nn
    body.headOption.fold(body)(first => s"${first.toUpper}${body.drop(1)}")

  /**
   * True while a manufacturing draft holds nothing worth confirming before removal (the chosen type alone does not count; a multiplier ×N other than
   * the default 1 does).
   */
  def isBlankDraft(snapshot: MfgSnapshot): Boolean =
    val core = snapshot.core
    List(core.catalogId, core.code, core.completionDate, core.description, core.employeeId).forall(_.trim.nn.isEmpty) &&
    core.quantity.trim.nn == "1" &&
    core.dependsOn.isEmpty &&
    snapshot.tasks.forall(task => task.taskId.trim.nn.isEmpty && task.hours.trim.nn.isEmpty && task.employeeId.trim.nn.isEmpty) &&
    snapshot.materials.forall(MaterialDrafts.isBlank)

  /** Short code of a manufacturing (chips "Dipende da"): the template code, or the typed code; empty while missing. */
  def mfgCode(core: MfgCoreState, catalog: String => Option[ManufacturingCatalogResponse]): String =
    if core.mode == "catalog" then catalog(core.catalogId).fold("")(_.code) else core.code.trim.nn

  /** Card title of a manufacturing: "code · name" of the template, or the typed code; empty while missing. */
  def mfgLabel(core: MfgCoreState, catalog: String => Option[ManufacturingCatalogResponse]): String =
    if core.mode == "catalog" then catalog(core.catalogId).fold("")(template => s"${template.code} · ${template.name}") else core.code.trim.nn

  /** Minutes as `h:mm h`. */
  def hoursText(minutes: Int): String = s"${Formats.duration(minutes)} h"

  /** "n task · h:mm h · € x", the compact totals line of a card, the recap and the mobile bar. */
  def totalsText(totals: OrderDrafts.MfgTotals): String =
    s"${totals.tasks} task · ${hoursText(totals.minutes)} · ${WarehouseFormats.formatEuro(totals.materialsCost)}"
end OrderCreateModel

/**
 * The "Nuovo ordine" page: a full-page form in three numbered sections (Testata, Lavorazioni, Riepilogo e conferma) with a sticky summary sidebar (a
 * bottom bar on mobile). Every rule lives in the pure [[OrderDrafts]]; errors stay hidden until a field is left or a submit is attempted
 * ([[FormTouch]]), and an invalid submit reveals and focuses the first issue. Mounted fresh on every opening, so each one starts from a new draft:
 * blank, or the copy of an existing order ([[OrderCopy]]). The manufacturing cards are [[OrderMfgDraftCard]]s, shared with the new manufacturings of
 * the edit page.
 */
object OrderCreateView:
  import OrderCreateModel.*

  private def normalizeStr(value: String): Option[String] = Some(value.trim.nn).filter(_.nonEmpty)

  /** The page, filled in with a copy of `source` if any; `onExit` goes back to the orders list (after a creation or a confirmed abandon). */
  def apply(deps: OrderFormView.Deps, source: Option[OrderResponse], onExit: () => Unit): HtmlElement =
    var keyCounter = 0
    def nextKey(): Int =
      keyCounter += 1
      keyCounter

    val today = DayText.today()
    val copied = source.map(OrderCopy.of(_, today, deps.catalogs.now(), () => nextKey()))
    val initialSnapshots = copied.fold(List.empty[MfgSnapshot])(_.manufacturings)
    // What the form started from: leaving it unchanged asks for no confirmation.
    var initialHeader = copied.fold(HeaderState.initial(today))(_.header)
    val header = Var(initialHeader)
    val mfgs = Var {
      val tasks = deps.tasks.now().map(task => task.id.toString -> task).toMap
      initialSnapshots.map(OrderMfgDraftCard.copiedDraft(_, tasks.get, () => nextKey()))
    }
    // Materials the draft lines are checked against, written by the drafts' materials editors once loaded.
    val materialsContext = Var(MaterialDrafts.Context.empty)
    // Synchronous mirrors of the loaded catalogs, read by event handlers and by submit.
    val mirrors = OrderFormView.CatalogMirrors(deps)
    val catalogs = mirrors.catalogs
    val tasksById = mirrors.tasksById
    val touch = FormTouch()
    // One card open at a time; `seen` are the cards collapsed at least once, whose status is shown from then on.
    val expanded = Var(Option.empty[Int])
    val seen = Var(Set.empty[Int])
    // Cards added after the last failed submit: that attempt does not make their errors visible until they are touched, collapsed or submitted again.
    val fresh = Var(Set.empty[Int])
    val submitting = Var(false)
    val submitError = Var(Option.empty[ApiError])
    val leaveOpen = Var(false)
    val removing = Var(Option.empty[Int])

    def catalogById(rawId: String): Option[ManufacturingCatalogResponse] = OrderMfgDraftCard.catalogLookup(catalogs.now())(rawId)

    // Customers created from this page ("Nuovo cliente"): listed (and named in the summary) at once, before the customer list reloads.
    val createdCustomers = Var(List.empty[(String, String)])
    val customerOptions: Signal[List[(String, String)]] =
      deps.customerOptions.combineWith(createdCustomers.signal).map { (loaded, created) =>
        val known = loaded.map(_._1).toSet
        loaded ++ created.filterNot((id, _) => known.contains(id))
      }
    val quickCreate = CustomerQuickCreate { created =>
      val id = created.id.toString
      createdCustomers.update(_ :+ (id -> Names.customer(created)))
      header.update(_.copy(customerId = id))
    }
    // Creating a customer needs the Admin role on the server: the shortcut is offered only to admins.
    val canCreateCustomer = AuthService.currentHasRole(Role.Admin)

    /** The touch tracker of the fields of card `key`: a past submit attempt counts unless the card is [[fresh]]. */
    def touchOf(key: Int): FormTouch = touch.scoped(fresh.signal.map(set => !set.contains(key)).distinct)

    /** Whether an issue is shown as an error (red) in the checklist: after a submit attempt, except for the fresh cards. */
    val emphasized: Signal[Issue => Boolean] =
      touch.submittedSignal
        .combineWith(fresh.signal)
        .map((attempted, freshKeys) => issue => attempted && !mfgKeyOf(issue.target).exists(freshKeys.contains))

    val snapshots: Signal[List[MfgSnapshot]] = OrderMfgDraftCard.snapshots(mfgs.signal)

    // What the validation and the delay check read; validated once per change, for both the checklist and the state of the delay check.
    val checkInputs = header.signal.combineWith(snapshots, catalogs.signal, materialsContext.signal).distinct
    val validated: Signal[List[Issue]] =
      checkInputs.map((h, list, templates, context) => OrderDrafts.validate(h, list, OrderMfgDraftCard.catalogLookup(templates), context))
    val issues: Signal[List[Issue]] = validated.distinct

    def currentIssues(): List[Issue] =
      OrderDrafts.validate(header.now(), mfgs.now().map(OrderMfgDraftCard.snapshotOf), catalogById, materialsContext.now())

    val totals: Signal[OrderDrafts.MfgTotals] =
      snapshots
        .combineWith(catalogs.signal, materialsContext.signal)
        .map((list, templates, context) => OrderDrafts.orderTotals(list, OrderMfgDraftCard.catalogLookup(templates), context))
        .distinct

    // Preview of the number the server will assign, refreshed when orders change (another creation can take it).
    val numberPreview: Signal[Option[String]] =
      loadable(AppBus.ordersTicks)(() => ApiClient.nextOrderNumber()).map(_.flatMap(_.toOption).map(_.number)).distinct

    // Stock of the materials the draft uses, loaded once a material line exists and refreshed on order and warehouse changes.
    val hasMaterials = snapshots.map(_.exists(_.materials.exists(row => !MaterialDrafts.isBlank(row)))).distinct
    val requirements: Signal[List[MaterialRequirementResponse]] = OrderFormView.stockRequirements(hasMaterials, None)
    val stockWarnings: Signal[Map[UUID, OrderDrafts.StockWarning]] =
      snapshots.combineWith(requirements).map((list, reqs) => OrderDrafts.stockWarnings(list.flatMap(_.materials), reqs)).distinct
    val stockWarningList: Signal[List[OrderDrafts.StockWarning]] = stockWarnings.map(_.values.toList.sortBy(_.internalCode))
    val stockFootnote = "Avviso non bloccante: l'ordine si può creare comunque."

    def isDirty(): Boolean =
      !OrderDrafts.isPristine(header.now(), mfgs.now().map(OrderMfgDraftCard.snapshotOf), initialHeader, initialSnapshots)

    /** A copied customer that is no longer among the `loaded` ones is cleared, so the form asks for another instead of failing on creation. */
    def dropUnknownCustomer(order: OrderResponse, loaded: List[(String, String)]): Unit =
      val id = order.customerId.toString
      if loaded.nonEmpty && !loaded.exists(_._1 == id) then
        initialHeader = initialHeader.copy(customerId = "")
        if header.now().customerId == id then header.update(_.copy(customerId = ""))

    // The inline message of the first issue of each target, indexed once per change, so each field looks its own up.
    val messageByTarget: Signal[Map[IssueTarget, String]] =
      issues.map(_.groupMapReduce(_.target)(issue => inlineMessage(issue.message))((first, _) => first))

    /** The inline message of the issue at `target` (the signal lets a task row follow its current index). */
    def rawAt(target: Signal[IssueTarget]): Signal[Option[String]] =
      messageByTarget.combineWith(target).map((byTarget, at) => byTarget.get(at)).distinct

    def rawFor(target: IssueTarget): Signal[Option[String]] = rawAt(Signal.fromValue(target))

    // ---- Navigation between cards and issues -------------------------------------------------------

    def expand(key: Int): Unit =
      expanded.now().filter(_ != key).foreach(previous => seen.update(_ + previous))
      expanded.set(Some(key))

    def collapse(key: Int): Unit =
      seen.update(_ + key)
      fresh.update(_ - key)
      if expanded.now().contains(key) then expanded.set(None)

    def toggle(key: Int): Unit = if expanded.now().contains(key) then collapse(key) else expand(key)

    def taskKeyAt(key: Int, index: Int): Option[Int] = mfgs.now().find(_.key == key).flatMap(_.tasks.now().lift(index)).map(_.key)

    /** Expands the card an issue belongs to and focuses its field. */
    def reveal(issue: Issue): Unit =
      mfgKeyOf(issue.target).foreach(expand)
      FormFocus.focus(domId(issue.target, taskKeyAt))

    /** "Fatto ✓": the card collapses and every one of its errors becomes visible. */
    def done(m: MfgDraft): Unit =
      touch.touchAll(cardIds.cardFieldIds(m))
      collapse(m.key)

    def addMfg(mode: String): Unit =
      val m = OrderMfgDraftCard.newDraft(mode, () => nextKey())
      if touch.attempted then fresh.update(_ + m.key)
      mfgs.update(_ :+ m)
      expand(m.key)
      FormFocus.focus(mfgFieldId(m.key, if mode == "catalog" then MfgField.Catalog else MfgField.Code))

    def removeMfg(key: Int): Unit =
      mfgs.update(_.filterNot(_.key == key))
      mfgs.now().foreach(other => other.state.update(core => core.copy(dependsOn = core.dependsOn - key.toString)))
      if expanded.now().contains(key) then expanded.set(None)
      FormFocus.focus(addMfgId)

    def requestRemove(key: Int): Unit =
      mfgs.now().find(_.key == key).foreach { m =>
        if isBlankDraft(OrderMfgDraftCard.snapshotOf(m)) then removeMfg(key) else removing.set(Some(key))
      }

    def requestLeave(): Unit = if isDirty() then leaveOpen.set(true) else onExit()

    // ---- Submit ------------------------------------------------------------------------------------

    /** The request of the form as it is: `None` while it has issues, an error when the customer or a manufacturing cannot be read. */
    def buildRequest(): Option[Either[ApiError, OrderRequest]] =
      Option.when(currentIssues().isEmpty) {
        val h = header.now()
        val drafts = mfgs.now().map(OrderMfgDraftCard.snapshotOf)
        val manufacturings = OrderDrafts.collectManufacturings(drafts, h.workDeadline, catalogById, materialsContext.now(), () => Uuids.random())
        (Uuids.parse(h.customerId), manufacturings) match
          case (None, _) => Left(ApiError("invalid-form", "Seleziona un cliente valido.", Nil))
          case (_, Left(err)) => Left(err)
          case (Some(customerId), Right(list)) =>
            Right(
              OrderRequest(
                customerId,
                Formats.toIso(h.creationDate),
                Formats.toIso(h.deliveryDate),
                Formats.toIso(h.workDeadline),
                h.priority,
                list,
                normalizeStr(h.description),
                OrderDrafts.collectDependencies(drafts),
              ),
            )
      }

    // ---- Delay check against the production plan --------------------------------------------------

    val feasibility = Var[FeasibilityState](FeasibilityState.Idle)
    // Bumped on every form change, so a preview answering after a newer change is dropped.
    var previewSeq = 0
    // The order waiting for "Crea comunque", with the check that found its delays (or failed).
    val delayPrompt = Var(Option.empty[(OrderRequest, FeasibilityState)])

    def toState(result: ApiClient.Result[OrderFeasibilityResponse]): FeasibilityState =
      result.fold(_ => FeasibilityState.Failed, FeasibilityState.Ready(_))

    /** A form change (`valid` when the form has no issues): the shown check is stale until the debounced [[previewCheck]] answers. */
    def invalidatePreview(valid: Boolean): Unit =
      previewSeq += 1
      feasibility.set(if valid then FeasibilityState.Checking else FeasibilityState.Idle)

    def previewCheck(): Unit =
      previewSeq += 1
      val seq = previewSeq
      buildRequest() match
        case Some(Right(request)) =>
          feasibility.set(FeasibilityState.Checking)
          ApiClient.checkOrder(request).foreach(result => if seq == previewSeq then feasibility.set(toState(result)))
        case _ => feasibility.set(FeasibilityState.Idle)

    /**
     * "Usa data proposta": the suggested work deadline (and a delivery date following it), with the manufacturings due on the old deadline day (see
     * [[OrderDrafts.followSuggestedDeadline]]); the preview runs again on the change.
     */
    def applySuggestion(day: String): Unit =
      val previous = header.now().workDeadline
      header.update(_.withSuggestedDeadline(day))
      mfgs.now().foreach(m => m.state.update(OrderDrafts.followSuggestedDeadline(_, previous, day)))
      FormFocus.focus(headerId(HeaderField.WorkDeadline))

    // ---- Submit ------------------------------------------------------------------------------------

    def create(request: OrderRequest): Unit =
      submitting.set(true)
      submitError.set(None)
      ApiClient.createOrder(request).foreach { result =>
        submitting.set(false)
        result match
          case Right(created) =>
            Notifications.success(s"Ordine ${created.number} creato")
            AppBus.mutatedOrders()
            onExit()
          case Left(err) =>
            showError(submitError, "Creazione ordine")(err)
            FormFocus.focus(submitErrorId)
      }

    /** Checks the order against the plan right before creating it: with delays (or when the check fails) the user decides in [[delayDialog]]. */
    def submit(): Unit =
      if !submitting.now() then
        currentIssues() match
          case first :: _ =>
            touch.attemptSubmit()
            fresh.set(Set.empty)
            reveal(first)
          case Nil =>
            buildRequest() match
              case Some(Left(err)) =>
                showError(submitError, "Creazione ordine")(err)
                FormFocus.focus(submitErrorId)
              case Some(Right(request)) =>
                submitting.set(true)
                submitError.set(None)
                ApiClient.checkOrder(request).foreach { result =>
                  val state = toState(result)
                  feasibility.set(state)
                  state match
                    case FeasibilityState.Ready(response) if !response.hasDelay => create(request)
                    case other =>
                      submitting.set(false)
                      delayPrompt.set(Some(request -> other))
                }
              case None => ()
    end submit

    // ---- Derived display ---------------------------------------------------------------------------

    def countStatus(count: Signal[Int]): Signal[SectionStatus] =
      count.combineWith(touch.submittedSignal).map { (n, attempted) =>
        if n == 0 then SectionStatus.Complete else if attempted then SectionStatus.Pending(n) else SectionStatus.Neutral
      }

    val headerStatus = countStatus(issues.map(_.count(issue => isHeader(issue.target))))
    val mfgsStatus = countStatus(issues.map(_.count(issue => !isHeader(issue.target))))
    val allStatus = countStatus(issues.map(_.size))

    // ---- Section 1: Testata ------------------------------------------------------------------------

    def headerField(labelText: String, field: HeaderField): FieldSpec =
      touch.spec(labelText, headerId(field), true, rawFor(IssueTarget.Header(field)))

    def dateInput(valueSignal: Signal[String], writer: HeaderState => String => HeaderState, bind: Modifier[HtmlElement]): HtmlElement =
      textInput(valueSignal, Observer[String](v => header.update(h => writer(h)(v))), "", "date").amend(bind)

    val deadlineField =
      OrderFormView.deadlineField(
        touch.spec(
          "Deadline fine lavorazione",
          headerId(HeaderField.WorkDeadline),
          true,
          s"Proposta: ${OrderDrafts.deadlineLeadDays} giorni prima della consegna",
          rawFor(IssueTarget.Header(HeaderField.WorkDeadline)),
        ),
        bind => dateInput(header.signal.map(_.workDeadline), h => h.withDeadline, bind),
        header.signal.map(h => h.workDeadlineManuallyEdited && h.deliveryDate.trim.nn.nonEmpty),
        () => header.update(_.withProposedDeadline),
        header.signal.map(OrderDrafts.deadlineAfterDelivery),
      )

    val headerSection =
      formSection(1, "Testata", "Cliente, date e priorità dell'ordine.", headerStatus)(
        div(
          cls := OrderFormView.headerGridCls,
          readField(
            "Numero ordine",
            child <-- numberPreview.map {
              case Some(number) =>
                div(
                  span(cls := "font-mono font-semibold text-slate-800", aria.describedBy := "oc-number-hint", number),
                  div(idAttr := "oc-number-hint", cls := "text-xs text-slate-500", OrderFormView.numberPreviewHint),
                )
              case None => span(cls := "text-slate-500", OrderFormView.numberAssignedLabel)
            },
          ),
          field(headerField("Cliente", HeaderField.Customer)) { bind =>
            val selected = header.signal.map(_.customerId)
            val select = Observer[String](v => header.update(_.copy(customerId = v)))
            if !canCreateCustomer then searchableSelect(selected, select, customerOptions, "Cerca cliente…", 20, bind)
            else
              div(
                searchableSelect(
                  selected,
                  select,
                  customerOptions,
                  "Cerca cliente…",
                  20,
                  bind,
                  ComboboxCreate(typed => if typed.isEmpty then "+ Nuovo cliente" else s"+ Crea nuovo cliente «$typed»", quickCreate.open),
                ),
                div(
                  cls := "mt-1 flex justify-end",
                  button(tpe := "button", cls := s"$btnLink text-xs", "+ Nuovo cliente", onClick --> (_ => quickCreate.open(""))),
                ),
              )
          },
          field(headerField("Data creazione", HeaderField.CreationDate))(bind =>
            dateInput(header.signal.map(_.creationDate), h => v => h.copy(creationDate = v), bind),
          ),
          field(headerField("Consegna cliente", HeaderField.DeliveryDate))(bind =>
            dateInput(header.signal.map(_.deliveryDate), h => h.withDelivery, bind),
          ),
          deadlineField,
          OrderFormView.priorityField(header.signal.map(_.priority), Observer[String](v => header.update(_.copy(priority = v))), "oc-priority"),
          OrderFormView.descriptionField(
            header.signal.map(_.description),
            Observer[String](v => header.update(_.copy(description = v))),
            "oc-description",
          ),
        ),
      )

    // ---- Section 2: Lavorazioni --------------------------------------------------------------------

    val cardContext = OrderMfgDraftCard.Context(
      cardIds,
      touchOf,
      rawAt,
      key => issues.map(_.count(issue => mfgKeyOf(issue.target).contains(key))).distinct,
      catalogs.signal,
      catalogById,
      deps.tasks,
      id => tasksById.now().get(id),
      deps.employeeOptions,
      header.signal.map(_.workDeadline),
      materialsContext.signal,
      materialsContext.writer,
      stockWarnings,
      () => nextKey(),
      snapshots,
      Signal.fromValue(0),
      true,
      expanded.signal,
      seen.signal,
      toggle,
    )

    def renderMfg(m: MfgDraft): HtmlElement =
      OrderMfgDraftCard(
        cardContext,
        m,
        button(tpe := "button", cls := btnDanger, "Rimuovi", onClick --> (_ => requestRemove(m.key))),
        div(
          cls := "flex justify-end border-t border-slate-100 pt-3",
          button(tpe := "button", cls := btnGhost, "Fatto ✓", onClick --> (_ => done(m))),
        ),
      )

    val addButtons =
      div(
        cls := "flex flex-wrap items-center gap-2",
        button(idAttr := addMfgId, tpe := "button", cls := btnGhost, "+ Da catalogo", onClick --> (_ => addMfg("catalog"))),
        button(tpe := "button", cls := btnGhost, "+ Personalizzata", onClick --> (_ => addMfg("custom"))),
      )

    val mfgsSection =
      formSection(2, "Lavorazioni", "Aggiungi le lavorazioni dal catalogo o personalizzate; apri una scheda per modificarla.", mfgsStatus)(
        div(cls := "space-y-3", children <-- mfgs.signal.split(_.key)((_, initial, _) => renderMfg(initial))),
        child <-- mfgs.signal.map(_.isEmpty).distinct.map { empty =>
          if empty then
            div(
              cls := "flex flex-col items-center gap-3 rounded-lg border border-dashed border-slate-300 px-4 py-8 text-center",
              p(cls := "text-sm text-slate-500", "Nessuna lavorazione. Aggiungine una dal catalogo o creane una personalizzata."),
              addButtons,
            )
          else addButtons
        },
        fieldError(s"$addMfgId-error", touch.visible(addMfgId, rawFor(IssueTarget.NoManufacturings))),
      )

    // ---- Section 3: Riepilogo e conferma -----------------------------------------------------------

    val recap =
      div(
        child <-- snapshots.combineWith(catalogs.signal, materialsContext.signal, header.signal.map(_.workDeadline)).map {
          (list, templates, context, deadline) =>
            val lookup = OrderMfgDraftCard.catalogLookup(templates)
            OrderFormView.recapList(
              list.map { s =>
                val day = DayText.short(if s.core.completionDate.trim.nn.nonEmpty then s.core.completionDate else deadline)
                OrderFormView.RecapItem(
                  mfgLabel(s.core, lookup),
                  totalsText(OrderDrafts.mfgTotals(s, lookup, context)),
                  day,
                  OrderDrafts.quantityOf(s.core),
                )
              },
            )
        },
        OrderFormView.recapTotal(totals.map(totalsText)),
        child.maybe <-- stockWarningList.map(list => OrderFormView.stockWarningsBox(list, stockFootnote).map(box => div(cls := "mt-3", box))),
        child.maybe <-- feasibility.signal.map(state => OrderFeasibility.box(state, applySuggestion).map(box => div(cls := "mt-3", box))),
      )

    val confirmSection =
      formSection(3, "Riepilogo e conferma", "Controlla i dati e crea l'ordine.", allStatus)(
        recap,
        div(
          cls := "space-y-2 lg:hidden",
          subheading("Da completare"),
          issueList(issues, _.message, emphasized, reveal),
        ),
        RegistryPage.submitError(submitError.signal, submitErrorId),
        // The one "Crea ordine" is in the sidebar (from `lg`) or in the bottom bar (below); here only "Annulla", on mobile.
        div(
          cls := "flex justify-end border-t border-slate-100 pt-3 lg:hidden",
          button(tpe := "button", cls := s"$btnGhost justify-center", "Annulla", onClick --> (_ => requestLeave())),
        ),
      )

    // ---- Sidebar & mobile bar ----------------------------------------------------------------------

    val summary = OrderFormView.Summary(
      numberPreview.map(_.getOrElse(OrderFormView.numberAssignedLabel)),
      OrderFormView.optionLabel(customerOptions, header.signal.map(_.customerId)),
      header.signal.map(h => orDash(DayText.long(h.deliveryDate))),
      header.signal.map(h => orDash(DayText.long(h.workDeadline))),
      header.signal.map(h => OrderFormView.priorityLabel(h.priority)),
      mfgs.signal.map(_.size),
      totals.map(_.minutes),
      totals.map(_.materialsCost),
    )

    val sidebar =
      OrderFormView.sidebar(summary)(
        child.maybe <-- feasibility.signal.map(state =>
          OrderFeasibility.box(state, applySuggestion).map(box => div(cls := "border-t border-slate-100 pt-3", box)),
        ),
        child.maybe <-- stockWarningList.map(list =>
          OrderFormView.stockWarningsBox(list, stockFootnote).map(box => div(cls := "border-t border-slate-100 pt-3", box)),
        ),
        div(
          cls := "space-y-2 border-t border-slate-100 pt-3",
          div(cls := subheadingCls, child.text <-- issues.map(list => if list.isEmpty then "Da completare" else s"Da completare (${list.size})")),
          issueList(issues, _.message, emphasized, reveal),
        ),
        formActions("Crea ordine", "Creazione…", submitting.signal, Some(() => requestLeave()), () => submit()),
      )

    val mobileBar =
      mobileSubmitBar(
        span(child.text <-- OrderFormView.mobileTotals(summary)),
        issueBadge(issues.map(_.size).distinct, () => currentIssues().headOption.foreach(reveal)),
        "Crea ordine",
        "Creazione…",
        submitting.signal,
        submitting.signal,
        () => submit(),
      )

    // ---- Dialogs -----------------------------------------------------------------------------------

    val leaveDialog =
      confirmDialog(
        leaveOpen.signal,
        Signal.fromValue("Abbandonare il nuovo ordine?"),
        Signal.fromValue("L'ordine non è stato creato: i dati inseriti andranno persi."),
        "Abbandona",
        "Continua a modificare",
        DialogTone.Danger,
        () => leaveOpen.set(false),
        () =>
          leaveOpen.set(false)
          onExit(),
      )

    val removeDialog =
      confirmDialog(
        removing.signal.map(_.isDefined),
        removing.signal.combineWith(snapshots, catalogs.signal).map { (pending, list, templates) =>
          val label =
            pending.flatMap(key => list.find(_.key == key)).map(s => mfgLabel(s.core, OrderMfgDraftCard.catalogLookup(templates))).getOrElse("")
          if label.isEmpty then "Rimuovere la lavorazione?" else s"Rimuovere la lavorazione «$label»?"
        },
        Signal.fromValue("I dati inseriti nella lavorazione andranno persi."),
        "Rimuovi",
        DialogTone.Danger,
        () => removing.set(None),
        () =>
          val pending = removing.now()
          removing.set(None)
          pending.foreach(removeMfg),
      )

    val delayDialog =
      confirmDialog(
        delayPrompt.signal.map(_.isDefined),
        delayPrompt.signal.map {
          case Some((_, FeasibilityState.Ready(response))) => OrderFeasibility.headline(response)
          case _ => "Impossibile verificare la pianificazione"
        },
        delayPrompt.signal.map {
          case Some((_, FeasibilityState.Ready(_))) => "Puoi creare l'ordine comunque, usare la data proposta o tornare a modificarlo."
          case _ => "Non è stato possibile controllare se l'ordine genera ritardi. Puoi crearlo comunque o riprovare."
        },
        "Crea comunque",
        DialogTone.Neutral,
        child.maybe <-- delayPrompt.signal.map {
          case Some((_, state @ FeasibilityState.Ready(_))) =>
            OrderFeasibility
              .box(
                state,
                day =>
                  delayPrompt.set(None)
                  applySuggestion(day),
              )
              .map(box => div(cls := "mt-4", box))
          case _ => None
        },
        Signal.fromValue(true),
        () => delayPrompt.set(None),
        () =>
          val pending = delayPrompt.now()
          delayPrompt.set(None)
          pending.foreach((request, _) => create(request)),
      )

    val copyNotes: List[HtmlElement] =
      source.toList.map(order =>
        infoNote(
          s"Copia dell'ordine ${order.number}: indica la nuova data di consegna e modifica ciò che serve. Date e avanzamento non sono copiati; " +
            "i materiali usano i prezzi di listino attuali.",
        ),
      ) ++ copied.flatMap(copy => OrderCopy.omittedText(copy.omitted)).map(warningNote)

    formPage(
      PageHeader(
        OrderFormView.backLabel,
        () => requestLeave(),
        Signal.fromValue(source.fold("Nuovo ordine")(order => s"Nuovo ordine da ${order.number}")),
        notes = copyNotes,
        initialFocus = PageFocus.FirstField,
      ),
    )(
      source.map(order => deps.customerOptions --> (loaded => dropUnknownCustomer(order, loaded))),
      NavigationGuard.guard("Abbandonare il nuovo ordine?", "L'ordine non è stato creato: i dati inseriti andranno persi.", () => isDirty()),
      mirrors.bind,
      summaryLayout(div(cls := "space-y-6", headerSection, mfgsSection, confirmSection), sidebar, mobileBar),
      validated.changes --> (list => invalidatePreview(list.isEmpty)),
      checkInputs.changes.debounce(800) --> (_ => previewCheck()),
      leaveDialog,
      removeDialog,
      delayDialog,
      quickCreate.element,
    )
  end apply
end OrderCreateView
