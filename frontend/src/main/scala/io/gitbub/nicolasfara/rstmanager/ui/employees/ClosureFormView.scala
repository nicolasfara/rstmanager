package io.gitbub.nicolasfara.rstmanager.ui.employees

import scala.concurrent.ExecutionContext.Implicits.global

import io.github.nicolasfara.rstmanager.api.Dtos.*

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.ui.{ AppBus, Components, DraftGuard, FormFocus, FormTouch, Notifications, RegistryPage }
import io.gitbub.nicolasfara.rstmanager.ui.Components.*
import io.gitbub.nicolasfara.rstmanager.ui.FormValidation.{ messageFor, FieldIssue }

/**
 * The company-closure form page, shown in place of the calendar (see [[CompanyCalendarTab]]): the same page creates a closure and changes one, a
 * period (first and last day inclusive) or a day recurring every year, with its reason, then the sticky action bar.
 *
 * Rules live in the pure [[ClosureForm]]. Errors show under their input once it was left or after a submit attempt; an invalid submit focuses the
 * first one. Leaving with unsaved changes asks first ([[DraftGuard]]); once a reload of `closures` no longer lists the edited closure, the page says
 * so, cannot be saved, and leaves without asking.
 */
object ClosureFormView:

  /** What the page is open for: a new closure, or the stored one the user clicked. */
  enum Target derives CanEqual:
    case New
    case Edit(closure: ClosureResponse)

  /** The page of `target`, mounted fresh for each opening; `onExit` goes back to the calendar, after a save or a confirmed leave. */
  def apply(target: Target, closures: Signal[Option[ApiClient.Result[List[ClosureResponse]]]], onExit: () => Unit): HtmlElement =
    val (initial, editedName) = target match
      case Target.New => (ClosureForm.empty, None)
      case Target.Edit(c) => (ClosureForm.fromResponse(c), Some(c.reason))
    val form = Var(initial)
    val touch = FormTouch()
    val submitting = Var(false)
    val submitError = Var(Option.empty[ApiError])
    // The baseline is the content at construction: the blank form, or the stored closure.
    val draft = DraftGuard[ClosureForm.State](() => form.now(), s => DraftGuard.discardTitle(s.editingId.map(_ => s.reason), "la nuova chiusura"))

    // The closure being edited disappeared from a successful reload (deleted elsewhere): it cannot be saved, and leaving does not ask.
    val gone = Var(false)

    val leave: () => Unit = () => if gone.now() then onExit() else draft.discardThen(() => onExit())

    // Always clickable: an invalid form reveals every error and focuses the first one; a pristine edit leaves without a request.
    def submit(): Unit =
      val current = form.now()
      if !submitting.now() && !gone.now() then
        if current.editingId.isDefined && !draft.isDirtyNow then onExit()
        else
          current.firstIssueOnScreen match
            case Some(first) =>
              touch.attemptSubmit()
              FormFocus.focus(ClosureForm.fieldId(first.field))
            case None =>
              submitting.set(true)
              submitError.set(None)
              val effect = current.editingId match
                case Some(id) => ApiClient.updateClosure(id, current.request)
                case None => ApiClient.createClosure(current.request)
              effect.foreach { result =>
                submitting.set(false)
                result match
                  case Right(_) =>
                    draft.markClean()
                    Notifications.success(s"Chiusura ${current.reason.trim} ${if current.editingId.isDefined then "salvata" else "creata"}")
                    AppBus.mutatedCalendar()
                    onExit()
                  case Left(err) =>
                    showError(submitError, "Salvataggio chiusura aziendale")(err)
                    FormFocus.focus(ClosureForm.submitErrorId)
              }
      end if
    end submit

    val issues: Signal[List[FieldIssue[ClosureForm.Field]]] = form.signal.map(_.issues)

    def spec(labelText: String, field: ClosureForm.Field): FieldSpec =
      touch.spec(labelText, ClosureForm.fieldId(field), true, issues.map(_.messageFor(field)).distinct)

    def textField(labelText: String, field: ClosureForm.Field, placeholderText: String, kind: String)(
        get: ClosureForm.State => String,
        set: (ClosureForm.State, String) => ClosureForm.State,
    ): HtmlElement =
      Components.field(spec(labelText, field))(bind =>
        textInput(form.signal.map(get), Observer[String](v => form.update(set(_, v))), placeholderText, kind).amend(bind),
      )

    def kindFields(annual: Boolean): HtmlElement =
      if annual then
        div(
          cls := "grid grid-cols-1 gap-x-6 gap-y-4 sm:grid-cols-2",
          textField("Giorno", ClosureForm.Field.Day, "1–31", "number")(_.day, (s, v) => s.copy(day = v)),
          Components.field(spec("Mese", ClosureForm.Field.Month))(bind =>
            staticSelect(form.signal.map(_.month), Observer[String](v => form.update(_.copy(month = v))), ClosureForm.monthOptions).amend(bind),
          ),
        )
      else
        div(
          cls := "grid grid-cols-1 gap-x-6 gap-y-4 sm:grid-cols-2",
          textField("Dal", ClosureForm.Field.StartDate, "", "date")(_.startDate, (s, v) => s.copy(startDate = v)),
          textField("Al (incluso)", ClosureForm.Field.EndDate, "", "date")(_.endDate, (s, v) => s.copy(endDate = v)),
        )

    val dirty: Signal[Boolean] = form.signal.combineWith(gone.signal).map((_, isGone) => !isGone && draft.isDirtyNow)
    val creating = initial.editingId.isEmpty

    formPage(
      PageHeader(
        backLabel = "← Torna al calendario",
        onBack = leave,
        title = Signal.fromValue(editedName.fold("Nuova chiusura")(name => s"Modifica chiusura «$name»")),
        context = List("Dipendenti", "Calendario aziendale"),
        notes = child.maybe <-- gone.signal.map(isGone =>
          Option.when(isGone)(
            warningNote(
              s"La chiusura «${editedName.getOrElse("")}» non esiste più: potrebbe essere stata eliminata da un altro utente. Le modifiche non possono essere salvate.",
            ),
          ),
        ),
        initialFocus = if creating then PageFocus.FirstField else PageFocus.Title,
      ),
    )(
      draft.bind,
      draft.dialog,
      DraftGuard.trackGone(closures, initial.editingId, _.id, gone)(() => draft.markClean()),
      formColumn(
        formSection("Chiusura", "I giorni in cui l'azienda è chiusa: un periodo, oppure un giorno che si ripete ogni anno.")(
          Components.field(FieldSpec("Tipo", "closure-kind"))(bind =>
            segmented(
              form.signal.map(_.kind),
              Observer[String](v => form.update(_.copy(kind = v))),
              ClosureForm.kindOptions,
              List(bind, aria.label := "Tipo di chiusura"),
            ),
          ),
          // `distinct`: the date/day inputs are rebuilt only when the kind changes, not on every keystroke.
          child <-- form.signal.map(_.isAnnual).distinct.map(kindFields),
          child.maybe <-- form.signal
            .map(_.isAnnual)
            .distinct
            .map(annual => Option.when(annual)(hint("Il 29 febbraio vale solo negli anni bisestili."))),
          textField("Motivo", ClosureForm.Field.Reason, "Es. Ferragosto", "text")(_.reason, (s, v) => s.copy(reason = v)),
          hint(CompanyCalendarTab.explanation),
          RegistryPage.submitError(submitError.signal, ClosureForm.submitErrorId),
        ),
        stickyActionBar(
          dirtyNote(dirty),
          formActionsInline(
            if creating then "Crea chiusura" else "Salva modifiche",
            if creating then "Creazione…" else "Salvataggio…",
            submitting.signal,
            gone.signal.map(isGone => Option.when(isGone)("La chiusura non esiste più.")),
            Some(leave),
            () => submit(),
          ),
        ),
      ),
    )
  end apply
end ClosureFormView
