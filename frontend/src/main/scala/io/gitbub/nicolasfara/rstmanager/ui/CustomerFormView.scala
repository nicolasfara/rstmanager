package io.gitbub.nicolasfara.rstmanager.ui

import scala.concurrent.ExecutionContext.Implicits.global

import io.github.nicolasfara.rstmanager.api.Dtos.*

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.ui.Components.*

/** What the customer form page shows: a blank new customer, or the stored customer the user clicked "Modifica" on. */
enum CustomerTarget derives CanEqual:
  case New
  case Edit(customer: CustomerResponse)

/**
 * The "Nuovo cliente" / "Modifica cliente «X»" page, shown in place of the customer list: one section per group of fields, then the sticky action
 * bar. `customers` is the list's load, so an edited customer deleted meanwhile (by another user) blocks the save; `onExit` goes back to the list.
 */
object CustomerFormView:

  private val submitErrorId = "cust-submit-error"

  def apply(target: CustomerTarget, customers: Signal[Option[ApiClient.Result[List[CustomerResponse]]]], onExit: () => Unit): HtmlElement =
    val initial = target match
      case CustomerTarget.New => CustomerForm.empty
      case CustomerTarget.Edit(customer) => CustomerForm.fromResponse(customer)
    val editingName = Option.when(initial.editingId.isDefined)(initial.displayName)
    val form = Var(initial)
    val touch = FormTouch()
    val submitting = Var(false)
    val formError = Var(Option.empty[ApiError])
    val gone = Var(false)
    // Once the record is gone the draft cannot be saved, so it no longer counts as unsaved work (`None`): leaving does not ask.
    val draft = DraftGuard[Option[CustomerForm.State]](
      () => Option.unless(gone.now())(form.now()),
      _ => DraftGuard.discardTitle(editingName, "il nuovo cliente"),
    )
    val leave = () => draft.discardThen(onExit)
    val isDirty = form.signal.combineWith(gone.signal).map(_ => draft.isDirtyNow)

    // Always clickable: an invalid form reveals every error and focuses the first one instead of sending; re-entrant clicks are ignored. Saving an
    // untouched existing customer just goes back.
    def submit(): Unit =
      val current = form.now()
      if !submitting.now() && !gone.now() then
        if current.editingId.isDefined && !draft.isDirtyNow then onExit()
        else
          current.issues.headOption match
            case Some(first) =>
              touch.attemptSubmit()
              FormFocus.focus(CustomerForm.fieldId(first.field))
            case None =>
              submitting.set(true)
              formError.set(None)
              val effect = current.editingId match
                case Some(id) => ApiClient.updateCustomer(id, current.request)
                case None => ApiClient.createCustomer(current.request)
              effect.foreach { result =>
                submitting.set(false)
                result match
                  case Right(_) =>
                    Notifications.success(s"Cliente ${current.displayName} ${if current.editingId.isDefined then "salvato" else "creato"}")
                    AppBus.mutatedCustomers()
                    onExit()
                  case Left(err) =>
                    showError(formError, "Salvataggio cliente")(err)
                    FormFocus.focus(submitErrorId)
              }
      end if
    end submit

    val fields = CustomerFields(form, touch)
    val anagrafica = formSection("Anagrafica", "")(fields.anagrafica)
    val contatti = formSection("Contatti", "")(fields.contatti)
    val indirizzo = formSection("Indirizzo", "")(fields.indirizzo)
    val datiFiscali = formSection("Dati fiscali", "")(fields.datiFiscali)
    val imbarcazione = formSection("Imbarcazione", "")(fields.imbarcazione)
    val note = formSection("Note", "")(fields.note, RegistryPage.submitError(formError.signal, submitErrorId))

    val goneReason = editingName.fold("")(name => s"Il cliente «$name» non esiste più")

    formPage(
      PageHeader(
        "← Torna ai clienti",
        leave,
        Signal.fromValue(editingName.fold("Nuovo cliente")(name => s"Modifica cliente «$name»")),
        context = "Clienti" :: editingName.toList,
        notes = child.maybe <-- gone.signal.map(
          Option.when(_)(
            warningNote(s"$goneReason: potrebbe essere stato eliminato da un altro utente. Le modifiche non possono essere salvate."),
          ),
        ),
        initialFocus = if editingName.isDefined then PageFocus.Title else PageFocus.FirstField,
      ),
    )(
      draft.bind,
      draft.dialog,
      DraftGuard.trackGone(customers, initial.editingId, _.id, gone)(() => draft.markClean()),
      formColumn(
        anagrafica,
        contatti,
        indirizzo,
        datiFiscali,
        imbarcazione,
        note,
        stickyActionBar(
          dirtyNote(isDirty),
          formActionsInline(
            if editingName.isDefined then "Salva modifiche" else "Crea cliente",
            if editingName.isDefined then "Salvataggio…" else "Creazione…",
            submitting.signal,
            gone.signal.map(Option.when(_)(goneReason)),
            Some(leave),
            () => submit(),
          ),
        ),
      ),
    )
  end apply
end CustomerFormView
