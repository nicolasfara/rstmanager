package io.github.nicolasfara.rstmanager.customer.domain

import io.github.nicolasfara.rstmanager.TextInput

import cats.data.ValidatedNec
import cats.syntax.all.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.cats.*
import io.github.iltotore.iron.constraint.all.*
import io.github.iltotore.iron.constraint.any.DescribedAs
import monocle.syntax.all.*

/** Refined constraint for a non-empty customer first name. */
type Name = DescribedAs[Not[Empty], "Il nome del cliente non può essere vuoto"]

/** Refined constraint for a non-empty customer surname. */
type Surname = DescribedAs[Not[Empty], "Il cognome del cliente non può essere vuoto"]

/** Refined constraint for an email address. */
type Email = DescribedAs[Match["^[A-Za-z0-9+_.-]+@[A-Za-z0-9.-]+$"], "L'email del cliente deve essere un indirizzo valido"]

/** Refined constraint for an international-style phone number. */
type PhoneNumber = DescribedAs[
  Match["\\+?[0-9]{8,15}"],
  "Il telefono del cliente deve avere da 8 a 15 cifre, con un + iniziale facoltativo",
]

/**
 * Contact details for a customer: the name and surname are required, the email and phone are optional.
 *
 * @param name
 *   Contact first name.
 * @param surname
 *   Contact surname.
 * @param email
 *   Contact email address.
 * @param phone
 *   Contact phone number.
 */
final case class ContactInfo(
    name: String :| Name,
    surname: String :| Surname,
    email: Option[String :| Email],
    phone: Option[String :| PhoneNumber],
) derives CanEqual:

  /** Returns a copy with a different email address. */
  def updateEmail(email: Option[String :| Email]): ContactInfo = this.focus(_.email).replace(email)

  /** Returns a copy with a different phone number. */
  def updatePhone(phone: Option[String :| PhoneNumber]): ContactInfo = this.focus(_.phone).replace(phone)

object ContactInfo:
  /**
   * Builds `ContactInfo` from raw values after applying refined validation: surrounding blanks are dropped, so a blank name or surname is rejected,
   * and a blank email or phone becomes absent.
   *
   * @param name
   *   Raw first name.
   * @param surname
   *   Raw surname.
   * @param email
   *   Raw email address, if any.
   * @param phone
   *   Raw phone number, if any.
   */
  def createContactInfo(name: String, surname: String, email: Option[String], phone: Option[String]): ValidatedNec[String, ContactInfo] =
    (
      TextInput.trimmed(name).refineValidatedNec[Name],
      TextInput.trimmed(surname).refineValidatedNec[Surname],
      TextInput.normalized(email).traverse(_.refineValidatedNec[Email]),
      TextInput.normalized(phone).traverse(_.refineValidatedNec[PhoneNumber]),
    ).mapN(ContactInfo.apply)

end ContactInfo
