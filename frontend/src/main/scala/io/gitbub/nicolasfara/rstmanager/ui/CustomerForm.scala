package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.{ CustomerRequest, CustomerResponse }

import io.gitbub.nicolasfara.rstmanager.ui.FormText.optional
import io.gitbub.nicolasfara.rstmanager.ui.FormValidation.{ messages, FieldIssue }

/**
 * Pure (DOM-free) state of the customer create/edit form: request building and field-addressed validation.
 *
 * Only the name and surname are required, as on the server. The optional values are checked only when filled, and only for the format the server
 * enforces (same patterns as the domain's refined types), so the form flags them before the round trip but is never stricter than the backend.
 */
object CustomerForm:

  val individual = "individual"
  val company = "company"

  val typeOptions: List[(String, String)] = List(individual -> "Privato", company -> "Azienda")

  /** The Italian label of a stored customer type ("Privato"/"Azienda"); an unknown value is shown as is. */
  def typeLabel(customerType: String): String = typeOptions.collectFirst { case (`customerType`, label) => label }.getOrElse(customerType)

  /** The city and country of a stored customer for the list ("Rimini, Italia"); `None` when both are missing. */
  def locationLine(c: CustomerResponse): Option[String] = Some(List(c.city, c.country).flatten.mkString(", ")).filter(_.nonEmpty)

  /** Where the customer's boat is moored for the list ("Rimini, posto B12"); empty when neither port nor berth is known. */
  def mooring(c: CustomerResponse): String = List(c.port, c.boatBerth.map(b => s"posto $b")).flatten.mkString(", ")

  /** The fields that can carry a validation issue. */
  enum Field derives CanEqual:
    case Name, Surname, Email, Phone, PostalCode, FiscalCode, Pec

  /** DOM id of the control of `field` (label `for`, inline error anchor, focus target). */
  def fieldId(field: Field): String = field match
    case Field.Name => "cust-name"
    case Field.Surname => "cust-surname"
    case Field.Email => "cust-email"
    case Field.Phone => "cust-phone"
    case Field.PostalCode => "cust-postal-code"
    case Field.FiscalCode => "cust-fiscal-code"
    case Field.Pec => "cust-pec"

  // Same shapes as the domain (`Email`, `PhoneNumber`, `PostalCode`, `FiscalCodeRule`, `VatNumberRule`, `TaxCodeRule`). The digit positions of a
  // fiscal code also accept the letters `LMNPQRSTUV` that replace them in the codes reassigned for homocody ("omocodia").
  private val emailPattern = "^[A-Za-z0-9+_.-]+@[A-Za-z0-9.-]+$".r
  private val phonePattern = "\\+?[0-9]{8,15}".r
  private val postalCodePattern = "[0-9]{5}".r
  private val fiscalCodePattern = "[A-Z]{6}[0-9LMNPQRSTUV]{2}[A-Z][0-9LMNPQRSTUV]{2}[A-Z][0-9LMNPQRSTUV]{3}[A-Z]".r
  private val vatNumberPattern = "[0-9]{11}".r
  private val taxCodePattern = "[A-Z]{6}[0-9LMNPQRSTUV]{2}[A-Z][0-9LMNPQRSTUV]{2}[A-Z][0-9LMNPQRSTUV]{3}[A-Z]|[0-9]{11}".r

  /** True for an Italian fiscal code in the shape the server accepts (`FiscalCodeRule`, omocodia included), compared upper case like the server. */
  def isFiscalCode(raw: String): Boolean = fiscalCodePattern.matches(raw.toUpperCase.nn)

  /**
   * True for a fiscal identifier the server stores on a customer (`TaxCodeRule`): a fiscal code or an 11-digit VAT number. The form checks the shape
   * of the customer's type ([[isFiscalCode]] for an individual, a VAT number for a company), which always satisfies this one.
   */
  def isTaxCode(raw: String): Boolean = taxCodePattern.matches(raw.toUpperCase.nn)

  /** The Italian VAT number check digit (Luhn-like), as verified by the server. */
  private def vatCheckDigitValid(vat: String): Boolean =
    val digits = vat.map(_.asDigit)
    val total = digits
      .take(10)
      .zipWithIndex
      .map { (digit, index) =>
        if index % 2 == 0 then digit
        else
          val doubled = digit * 2
          if doubled > 9 then doubled - 9 else doubled
      }
      .sum
    (10 - total % 10) % 10 == digits(10)

  final case class State(
      editingId: Option[UUID],
      name: String,
      surname: String,
      email: String,
      phone: String,
      street: String,
      city: String,
      postalCode: String,
      country: String,
      fiscalCode: String,
      customerType: String,
      businessName: String,
      pec: String,
      notes: String,
      boatModel: String,
      boatName: String,
      boatBerth: String,
      port: String,
  ) derives CanEqual:
    def isCompany: Boolean = customerType == company

    /** How the customer is named in the UI: the business name when there is one, else name and surname. */
    def displayName: String =
      val business = businessName.trim.nn
      if business.nonEmpty then business else s"${name.trim} ${surname.trim}".trim.nn

    /** "Partita IVA" for a company, "Codice fiscale" for an individual. */
    def fiscalCodeLabel: String = if isCompany then "Partita IVA" else "Codice fiscale"

    def request: CustomerRequest =
      CustomerRequest(
        name.trim.nn,
        surname.trim.nn,
        optional(email),
        optional(phone),
        optional(street),
        optional(city),
        optional(postalCode),
        optional(country),
        optional(fiscalCode),
        customerType,
        optional(businessName),
        optional(pec),
        optional(notes),
        optional(boatModel),
        optional(boatName),
        optional(boatBerth),
        optional(port),
      )

    private def fiscalCodeIssue: Option[String] = optional(fiscalCode).flatMap { raw =>
      if isCompany then
        if !vatNumberPattern.matches(raw) then Some("Partita IVA non valida (11 cifre)")
        else Option.unless(vatCheckDigitValid(raw))("Partita IVA non valida (cifra di controllo errata)")
      else Option.unless(isFiscalCode(raw))("Codice fiscale non valido (16 caratteri, es. RSSMRA80A01H501U)")
    }

    /** The issues in form order: name, surname, contacts, postal code, fiscal identifier. */
    def issues: List[FieldIssue[Field]] =
      List(
        Option.when(name.trim.nn.isEmpty)(FieldIssue(Field.Name, "Nome obbligatorio")),
        Option.when(surname.trim.nn.isEmpty)(FieldIssue(Field.Surname, "Cognome obbligatorio")),
        optional(email).filterNot(emailPattern.matches).map(_ => FieldIssue(Field.Email, "Email non valida")),
        optional(phone)
          .filterNot(phonePattern.matches)
          .map(_ => FieldIssue(Field.Phone, "Telefono non valido (8–15 cifre senza spazi, + iniziale facoltativo)")),
        optional(pec).filterNot(emailPattern.matches).map(_ => FieldIssue(Field.Pec, "PEC non valida")),
        optional(postalCode).filterNot(postalCodePattern.matches).map(_ => FieldIssue(Field.PostalCode, "CAP non valido (5 cifre)")),
        fiscalCodeIssue.map(FieldIssue(Field.FiscalCode, _)),
      ).flatten

    def errors: List[String] = issues.messages
  end State

  val empty: State = State(None, "", "", "", "", "", "", "", "IT", "", individual, "", "", "", "", "", "", "")

  def fromResponse(c: CustomerResponse): State =
    State(
      Some(c.id),
      c.name,
      c.surname,
      c.email.getOrElse(""),
      c.phone.getOrElse(""),
      c.street.getOrElse(""),
      c.city.getOrElse(""),
      c.postalCode.getOrElse(""),
      c.country.getOrElse(""),
      c.fiscalCode.getOrElse(""),
      c.customerType,
      c.businessName.getOrElse(""),
      c.pec.getOrElse(""),
      c.notes.getOrElse(""),
      c.boatModel.getOrElse(""),
      c.boatName.getOrElse(""),
      c.boatBerth.getOrElse(""),
      c.port.getOrElse(""),
    )
end CustomerForm
