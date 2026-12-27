package io.github.nicolasfara.rstmanager.service.http

import java.time.LocalDate
import java.util.Locale

import io.github.nicolasfara.rstmanager.service.codecs.CommonCodecs

import cats.data.ValidatedNec
import cats.syntax.all.*
import com.github.nscala_time.time.Imports.DateTime

/**
 * What the request DTOs of the English-speaking APIs (orders, planning, employees, company calendar) share: required fields, `kind`-like
 * discriminators, and the date formats of their wire.
 */
object RequestParsing:
  /** The value of the optional field at `path`, which the request must carry. */
  def required[A](value: Option[A], path: String): ValidatedNec[String, A] = value.toValidNec(s"$path is required.")

  /** A discriminator (`kind`, `status`, `priority`, …) as it is matched: no surrounding blanks, lower case, `-` read as `_`. */
  def normalizeKind(value: String): String = value.trim.nn.toLowerCase(Locale.ROOT).nn.replace('-', '_').nn

  /** An ISO-8601 date-time, in the offset it is written with. */
  def parseDateTime(value: String, path: String): ValidatedNec[String, DateTime] =
    Either.catchNonFatal(DateTime.parse(value)).leftMap(_ => s"$path must be an ISO-8601 date-time.").toValidatedNec

  /** A date-time as the API writes it (ISO-8601, with its offset). */
  def formatDateTime(value: DateTime): String = value.toString

  /** Accepts `YYYY-MM-DD` or an ISO-8601 date-time (as the frontend sends), keeping only its calendar date. */
  def parseCalendarDay(value: String, path: String): ValidatedNec[String, LocalDate] =
    CommonCodecs.parseCalendarDay(value).leftMap(_ => s"$path must be an ISO-8601 date.").toValidatedNec

  /** Calendar days keep the `YYYY-MM-DDT00:00:00.000Z` wire format the API has always returned, so clients are unaffected. */
  def formatCalendarDay(value: LocalDate): String = s"${value}T00:00:00.000Z"
end RequestParsing
