package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.scalajs.js

/** Small presentation helpers: date formatting, id shortening and a stable colour palette per order. */
object Formats:

  private def pad2(value: Int): String = if value < 10 then s"0$value" else value.toString

  /** HTML date inputs yield `yyyy-MM-dd`; the API expects a full ISO-8601 instant. */
  def toIso(day: String): String = if day.isEmpty then "" else s"${day}T00:00:00.000Z"

  /**
   * The `YYYY-MM-DD` calendar day of a date the server sends as `YYYY-MM-DDT00:00:00.000Z` (contracts, overrides, closures): its date prefix, read
   * without any time-zone shift. A bare `YYYY-MM-DD` is returned unchanged.
   */
  def calendarDay(iso: String): String = iso.trim.nn.take(10)

  /** Formats an ISO-8601 string as `dd/MM/yyyy`; falls back to the raw value if unparseable. */
  def date(iso: String): String =
    val parsed = new js.Date(iso)
    if parsed.getTime().isNaN then iso
    else s"${pad2(parsed.getDate().toInt)}/${pad2(parsed.getMonth().toInt + 1)}/${parsed.getFullYear().toInt}"

  /** Formats an ISO-8601 string as `dd/MM/yyyy HH:mm`. */
  def dateTime(iso: String): String =
    val parsed = new js.Date(iso)
    if parsed.getTime().isNaN then iso
    else s"${date(iso)} ${pad2(parsed.getHours().toInt)}:${pad2(parsed.getMinutes().toInt)}"

  /** Formats a task duration given in total minutes as `H:MM` (e.g. 95 -> "1:35", 20 -> "0:20"). */
  def duration(minutes: Int): String = s"${minutes / 60}:${pad2(minutes % 60)}"

  /**
   * Parses a task duration into total minutes. A value with a colon is read as `H:MM` (minutes in `0..59`); a plain integer is read as whole hours
   * (`8` -> 480). Returns `None` for any malformed or negative input, so callers can gate form submission on it.
   */
  def parseDuration(text: String): Option[Int] =
    val trimmed = text.trim.nn
    if trimmed.isEmpty then None
    else
      val colon = trimmed.indexOf(":")
      if colon < 0 then trimmed.toIntOption.filter(_ >= 0).map(_ * 60)
      else
        val hoursPart = trimmed.substring(0, colon).nn
        val minsPart = trimmed.substring(colon + 1).nn
        (hoursPart.toIntOption, minsPart.toIntOption) match
          case (Some(hours), Some(mins)) if hours >= 0 && mins >= 0 && mins < 60 => Some(hours * 60 + mins)
          case _ => None

  /** First segment of a UUID, handy for compact labels when no human name is available. */
  def shortId(id: UUID): String = id.toString.take(8)

  /**
   * Whole calendar days from `fromIso` to `toIso` (negative when `toIso` is earlier), comparing the local days and ignoring the time of day: from
   * 09/12 18:00 to 10/12 08:00 is 1 day, as the two dates shown. `None` if either is unparseable.
   */
  def daysUntil(fromIso: String, toIso: String): Option[Int] =
    val from = new js.Date(fromIso)
    val to = new js.Date(toIso)
    // The local day of a date as a day number (UTC midnight of the same calendar day, so DST shifts do not count).
    def dayNumber(d: js.Date): Double = js.Date.UTC(d.getFullYear().toInt, d.getMonth().toInt, d.getDate().toInt) / 86400000.0
    if from.getTime().isNaN || to.getTime().isNaN then None
    else Some(math.round(dayNumber(to) - dayNumber(from)).toInt)

  /** Extracts the local calendar date as `YYYY-MM-DD` from any ISO datetime string (ignores time and timezone offset). */
  def dateKey(iso: String): String =
    val d = new js.Date(iso)
    if d.getTime().isNaN then iso
    else s"${d.getFullYear().toInt}-${pad2(d.getMonth().toInt + 1)}-${pad2(d.getDate().toInt)}"

  /** Returns a stable `YYYY-MM-DD` key for the Monday of the week containing `iso`. Used to group planning days by week. */
  def weekKey(iso: String): String =
    val d = new js.Date(iso)
    val day = d.getDay().toInt // 0=Sun, 1=Mon, …, 6=Sat
    val diffToMonday = if day == 0 then -6 else 1 - day
    val monday = new js.Date(d.getTime() + diffToMonday.toDouble * 86400000.0)
    s"${monday.getFullYear().toInt}-${pad2(monday.getMonth().toInt + 1)}-${pad2(monday.getDate().toInt)}"

  /** Returns the five `YYYY-MM-DD` keys for Mon–Fri of the week whose Monday is `mondayKey`. */
  def weekDays(mondayKey: String): List[String] =
    val monday = new js.Date(mondayKey)
    (0 until 5).map { offset =>
      val d = new js.Date(monday.getTime() + offset.toDouble * 86400000.0)
      s"${d.getFullYear().toInt}-${pad2(d.getMonth().toInt + 1)}-${pad2(d.getDate().toInt)}"
    }.toList
end Formats
