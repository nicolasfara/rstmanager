package io.gitbub.nicolasfara.rstmanager.ui

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.ui.Components.*
import io.gitbub.nicolasfara.rstmanager.ui.FormValidation.{ messageFor, FieldIssue }

/**
 * The field groups of the customer form, bound to `form` with errors gated by `touch`: shared by the full "Nuovo/Modifica cliente" page
 * ([[CustomerFormView]], one card per group) and the quick creation dialog of the order page ([[CustomerQuickCreate]], fieldsets). Each group is a
 * bare grid, so the caller picks the wrapper. The DOM ids are [[CustomerForm.fieldId]]: only one customer form is on screen at a time.
 */
final class CustomerFields(form: Var[CustomerForm.State], touch: FormTouch):

  private val issues: Signal[List[FieldIssue[CustomerForm.Field]]] = form.signal.map(_.issues)
  private def errorOf(field: CustomerForm.Field): Signal[Option[String]] = issues.map(_.messageFor(field)).distinct

  /** An optional text field without a validation rule. */
  private def plainSpec(labelText: String, id: String): FieldSpec = FieldSpec(labelText, id)

  /** A text field with a validation rule, its error gated by [[FormTouch]]. */
  private def checkedSpec(labelText: String, field: CustomerForm.Field, required: Boolean): FieldSpec =
    touch.spec(labelText, CustomerForm.fieldId(field), required, errorOf(field))

  private def textField(
      spec: FieldSpec,
      get: CustomerForm.State => String,
      set: (CustomerForm.State, String) => CustomerForm.State,
      placeholderText: String,
      inputType: String,
  ): HtmlElement =
    Components.field(spec)(bind =>
      textInput(form.signal.map(get), Observer[String](v => form.update(set(_, v))), placeholderText, inputType).amend(bind),
    )

  private def wide(el: HtmlElement): HtmlElement = el.amend(cls := "sm:col-span-2")
  private def grid(content: Modifier[HtmlElement]*): HtmlElement = div(cls := "grid grid-cols-1 gap-x-6 gap-y-4 sm:grid-cols-2", content)

  /** Type, business name (for a company, or when a stored individual still has one, so it is never hidden), name and surname. */
  def anagrafica: HtmlElement =
    grid(
      wide(
        Components.field(FieldSpec("Tipo", "cust-type"))(bind =>
          segmented(
            form.signal.map(_.customerType),
            Observer[String](v => form.update(_.copy(customerType = v))),
            CustomerForm.typeOptions,
            List(bind, aria.label := "Tipo cliente"),
          ),
        ),
      ),
      child.maybe <-- form.signal.map(s => s.isCompany || s.businessName.trim.nn.nonEmpty).distinct.map { shown =>
        Option.when(shown)(
          wide(
            textField(
              FieldSpec("Ragione sociale", "cust-business-name", hintText = Some("Nome e cognome sono quelli del referente.")),
              _.businessName,
              (s, v) => s.copy(businessName = v),
              "Cantiere Rossi Srl",
              "text",
            ),
          ),
        )
      },
      textField(checkedSpec("Nome", CustomerForm.Field.Name, required = true), _.name, (s, v) => s.copy(name = v), "", "text"),
      textField(checkedSpec("Cognome", CustomerForm.Field.Surname, required = true), _.surname, (s, v) => s.copy(surname = v), "", "text"),
    )

  def contatti: HtmlElement =
    grid(
      wide(
        textField(
          checkedSpec("Email", CustomerForm.Field.Email, required = false),
          _.email,
          (s, v) => s.copy(email = v),
          "nome@esempio.it",
          "email",
        ),
      ),
      textField(checkedSpec("Telefono", CustomerForm.Field.Phone, required = false), _.phone, (s, v) => s.copy(phone = v), "+393331234567", "tel"),
      textField(checkedSpec("PEC", CustomerForm.Field.Pec, required = false), _.pec, (s, v) => s.copy(pec = v), "nome@pec.it", "email"),
    )

  def indirizzo: HtmlElement =
    grid(
      wide(textField(plainSpec("Via", "cust-street"), _.street, (s, v) => s.copy(street = v), "Via Roma 1", "text")),
      textField(checkedSpec("CAP", CustomerForm.Field.PostalCode, required = false), _.postalCode, (s, v) => s.copy(postalCode = v), "", "text"),
      textField(plainSpec("Città", "cust-city"), _.city, (s, v) => s.copy(city = v), "", "text"),
      textField(plainSpec("Paese", "cust-country"), _.country, (s, v) => s.copy(country = v), "IT", "text"),
    )

  /**
   * The fiscal identifier: its label (and the format checked) follow the customer type; rebuilt only when the type changes, not on every keystroke.
   */
  def datiFiscali: HtmlElement =
    grid(
      child <-- form.signal.map(_.fiscalCodeLabel).distinct.map { labelText =>
        textField(
          checkedSpec(labelText, CustomerForm.Field.FiscalCode, required = false),
          _.fiscalCode,
          (s, v) => s.copy(fiscalCode = v),
          "",
          "text",
        )
      },
    )

  def imbarcazione: HtmlElement =
    grid(
      textField(plainSpec("Nome barca", "cust-boat-name"), _.boatName, (s, v) => s.copy(boatName = v), "", "text"),
      textField(plainSpec("Modello", "cust-boat-model"), _.boatModel, (s, v) => s.copy(boatModel = v), "", "text"),
      textField(plainSpec("Porto", "cust-port"), _.port, (s, v) => s.copy(port = v), "", "text"),
      textField(plainSpec("Posto barca", "cust-berth"), _.boatBerth, (s, v) => s.copy(boatBerth = v), "", "text"),
    )

  def note: HtmlElement =
    Components.field(FieldSpec("Note generiche", "cust-notes"))(bind =>
      textAreaInput(form.signal.map(_.notes), Observer[String](v => form.update(_.copy(notes = v))), "").amend(bind),
    )
end CustomerFields
