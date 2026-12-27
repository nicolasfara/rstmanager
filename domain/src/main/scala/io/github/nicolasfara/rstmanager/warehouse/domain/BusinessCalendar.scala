package io.github.nicolasfara.rstmanager.warehouse.domain

import java.time.{ Instant, LocalDate, ZoneId, ZonedDateTime }

/**
 * Business days of the warehouse: the calendar day an instant falls on in the company's fixed time zone (`Europe/Rome`), whatever the zone of the
 * server or of the browser.
 *
 * Warehouse decisions take their day from the command time (`context.command.time`), never from the clock, so replaying a journal is deterministic.
 */
object BusinessCalendar:
  /** The company's time zone. */
  val zone: ZoneId = ZoneId.of("Europe/Rome").nn

  /** The business day `instant` falls on. */
  def day(instant: Instant): LocalDate = LocalDate.ofInstant(instant, zone).nn

  /** The business day `dateTime` falls on, whatever the zone it is expressed in. */
  def day(dateTime: ZonedDateTime): LocalDate = day(dateTime.toInstant.nn)

  /** Chronological order of business days. */
  given dayOrdering: Ordering[LocalDate] = Ordering.fromLessThan(_.isBefore(_))
