package io.gitbub.nicolasfara.rstmanager.ui

import scala.concurrent.ExecutionContext.Implicits.global

import io.github.nicolasfara.rstmanager.api.Dtos.*

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.ui.Components.*
import org.scalajs.dom

/**
 * Pure part of the quick customer creation: the draft a search text starts from, so what the user typed while looking for the customer is not lost.
 */
private[ui] object CustomerQuickCreateModel:

  /** Trailing words that mark a business name ("Rossi Srl", "Nautica S.p.A."). */
  private val companySuffixes = Set("srl", "srls", "spa", "snc", "sas", "sapa", "scarl", "coop", "ltd", "gmbh", "sa")

  private def looksLikeCompany(words: List[String]): Boolean =
    words.size > 1 && words.lastOption.exists(word => companySuffixes.contains(word.toLowerCase.nn.filter(_.isLetter)))

  /**
   * The new customer prefilled from `typed`: a business name (company) when it ends with a company suffix, otherwise the first word as the name and
   * the rest as the surname (an individual); blank text gives the empty form.
   */
  def prefill(typed: String): CustomerForm.State =
    val words = typed.trim.nn.split("\\s+").nn.toList.map(_.nn).filter(_.nonEmpty)
    words match
      case Nil => CustomerForm.empty
      case _ if looksLikeCompany(words) => CustomerForm.empty.copy(customerType = CustomerForm.company, businessName = words.mkString(" "))
      case first :: rest => CustomerForm.empty.copy(name = first, surname = rest.mkString(" "))

  /** The fields shown only under "Altri dati": an issue there opens that group before the focus moves to it. */
  def isSecondary(field: CustomerForm.Field): Boolean = field match
    case CustomerForm.Field.PostalCode | CustomerForm.Field.FiscalCode => true
    case _ => false
end CustomerQuickCreateModel

/**
 * The "Nuovo cliente" dialog of the order page: creates a customer without leaving the order being drafted, then hands it to `onCreated` (which
 * selects it). The essentials (type, name, contacts) are in view; address, fiscal data, boat and notes sit under a collapsed "Altri dati", since they
 * can be completed later from the customer registry. Same validation as the customers page ([[CustomerForm]]), errors shown on leaving a field or
 * after a submit attempt. Enter in a field submits.
 */
final class CustomerQuickCreate(onCreated: CustomerResponse => Unit):
  import CustomerQuickCreateModel.*

  private val isOpen = Var(false)
  private val form = Var(CustomerForm.empty)
  private val touch = FormTouch()
  private val submitting = Var(false)
  private val formError = Var(Option.empty[ApiError])
  private val showMore = Var(false)

  private val submitErrorId = "cust-quick-submit-error"
  private val moreId = "cust-quick-more"

  /** Opens the dialog on a new draft prefilled from `typed` (the search text of the customer field, possibly empty). */
  def open(typed: String): Unit =
    form.set(prefill(typed))
    touch.reset()
    formError.set(None)
    showMore.set(false)
    submitting.set(false)
    isOpen.set(true)

  private def close(): Unit = if !submitting.now() then isOpen.set(false)

  /** Focuses the element `id` on the next frame (after "Altri dati" expands); the browser scrolls the dialog body, not the page behind, to it. */
  private def focusInDialog(id: String): Unit =
    val _ = dom.window.requestAnimationFrame { _ =>
      dom.document.getElementById(id) match
        case element: dom.HTMLElement => element.focus()
        case _ => ()
    }

  private def submit(): Unit =
    val current = form.now()
    if !submitting.now() then
      current.issues.headOption match
        case Some(first) =>
          touch.attemptSubmit()
          if isSecondary(first.field) then showMore.set(true)
          focusInDialog(CustomerForm.fieldId(first.field))
        case None =>
          submitting.set(true)
          formError.set(None)
          ApiClient.createCustomer(current.request).foreach { result =>
            submitting.set(false)
            result match
              case Right(created) =>
                Notifications.success(s"Cliente ${current.displayName} creato e selezionato")
                AppBus.mutatedCustomers()
                isOpen.set(false)
                onCreated(created)
              case Left(err) =>
                showError(formError, "Creazione cliente")(err)
                focusInDialog(submitErrorId)
          }
    end if
  end submit

  private val fields = CustomerFields(form, touch)

  /** Enter in a single-line field submits (not in the notes, nor on the type buttons). */
  private val enterSubmits: Modifier[HtmlElement] = onKeyDown --> { event =>
    event.target match
      case _: dom.HTMLInputElement if event.key == "Enter" =>
        event.preventDefault()
        submit()
      case _ => ()
  }

  private val moreToggle: HtmlElement =
    button(
      tpe := "button",
      cls := s"$btnLink no-underline",
      aria.expanded <-- showMore.signal,
      aria.controls := moreId,
      span(aria.hidden := true, cls := "inline-block w-3 text-xs", child.text <-- showMore.signal.map(if _ then "▾" else "▸")),
      "Altri dati",
      span(cls := "font-normal text-slate-400", "· indirizzo, dati fiscali, imbarcazione, note"),
      onClick --> (_ => showMore.update(!_)),
    )

  private val body: HtmlElement =
    div(
      cls := "space-y-6",
      enterSubmits,
      fieldGroup("Anagrafica")(fields.anagrafica),
      fieldGroup("Contatti")(fields.contatti),
      div(
        cls := "space-y-4 border-t border-slate-100 pt-4",
        moreToggle,
        // Kept mounted while collapsed (just hidden), so what was typed there survives toggling.
        div(
          idAttr := moreId,
          cls := "space-y-6",
          cls <-- showMore.signal.map(if _ then "" else "hidden"),
          fieldGroup("Indirizzo")(fields.indirizzo),
          fieldGroup("Dati fiscali")(fields.datiFiscali),
          fieldGroup("Imbarcazione")(fields.imbarcazione),
          fields.note,
        ),
      ),
      child.maybe <-- formError.signal.map(_.map(err => div(idAttr := submitErrorId, tabIndex := -1, errorBanner(err)))),
    )

  private val footer: HtmlElement =
    div(
      cls := "flex flex-wrap items-center gap-2",
      p(cls := "text-xs text-slate-500", "Potrai completare l'anagrafica in seguito da Clienti."),
      formActionsInline("Crea e seleziona", "Creazione…", submitting.signal, Some(() => close()), () => submit()),
    )

  val element: HtmlElement =
    formDialog(isOpen.signal, "Nuovo cliente", "Il cliente viene aggiunto all'anagrafica e selezionato nell'ordine.", () => close())(body, footer)
end CustomerQuickCreate
