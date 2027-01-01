package io.github.nicolasfara.rstmanager.service.http

import java.time.{ LocalDate, ZonedDateTime }
import java.util.Locale

import io.github.nicolasfara.rstmanager.service.codecs.CommonCodecs

import cats.data.ValidatedNec
import cats.syntax.all.*

/**
 * What the request DTOs of the English-speaking APIs (orders, planning, employees, company calendar) share: required fields, `kind`-like
 * discriminators, and the date formats of their wire.
 */
object RequestParsing:
  /** The value of the optional field at `path`, which the request must carry. */
  def required[A](value: Option[A], path: String): ValidatedNec[String, A] = value.toValidNec(s"$path: campo obbligatorio.")

  /** A discriminator (`kind`, `status`, `priority`, …) as it is matched: no surrounding blanks, lower case, `-` read as `_`. */
  def normalizeKind(value: String): String = value.trim.nn.toLowerCase(Locale.ROOT).nn.replace('-', '_').nn

  /** An ISO-8601 date-time, in the offset it is written with. */
  def parseDateTime(value: String, path: String): ValidatedNec[String, ZonedDateTime] =
    CommonCodecs.parseDateTime(value).leftMap(_ => s"$path: deve essere una data e ora ISO-8601 (es. 2026-06-15T09:00:00.000Z).").toValidatedNec

  /** A date-time as the API writes it (ISO-8601, with its offset). */
  def formatDateTime(value: ZonedDateTime): String = CommonCodecs.formatDateTime(value)

  /** Accepts `YYYY-MM-DD` or an ISO-8601 date-time (as the frontend sends), keeping only its calendar date. */
  def parseCalendarDay(value: String, path: String): ValidatedNec[String, LocalDate] =
    CommonCodecs.parseCalendarDay(value).leftMap(_ => s"$path: deve essere una data ISO-8601 (AAAA-MM-GG).").toValidatedNec

  /** Calendar days keep the `YYYY-MM-DDT00:00:00.000Z` wire format the API has always returned, so clients are unaffected. */
  def formatCalendarDay(value: LocalDate): String = s"${value}T00:00:00.000Z"
end RequestParsing
