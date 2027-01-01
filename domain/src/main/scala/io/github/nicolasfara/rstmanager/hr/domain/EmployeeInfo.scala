package io.github.nicolasfara.rstmanager.hr.domain

import io.github.nicolasfara.rstmanager.TextInput

import cats.data.ValidatedNec
import cats.syntax.all.*
import io.github.iltotore.iron.*
import io.github.iltotore.iron.cats.*
import io.github.iltotore.iron.constraint.all.*
import io.github.iltotore.iron.constraint.any.DescribedAs

/** Refined constraint for a non-empty employee first name. */
type Name = DescribedAs[Not[Empty], "Il nome del dipendente non può essere vuoto"]

/** Refined constraint for a non-empty employee surname. */
type Surname = DescribedAs[Not[Empty], "Il cognome del dipendente non può essere vuoto"]

/**
 * Employee personal information stored independently from contract data.
 *
 * @param name
 *   Employee first name.
 * @param surname
 *   Employee surname.
 */
final case class EmployeeInfo(name: String :| Name, surname: String :| Surname) derives CanEqual

object EmployeeInfo:
  /** Creates `EmployeeInfo` from raw name components, without surrounding blanks (a blank name or surname is rejected). */
  def createEmployeeInfo(name: String, surname: String): ValidatedNec[String, EmployeeInfo] =
    (
      TextInput.trimmed(name).refineValidatedNec[Name],
      TextInput.trimmed(surname).refineValidatedNec[Surname],
    ).mapN(EmployeeInfo.apply)
