package io.github.nicolasfara.rstmanager.time

import java.time.{ Instant, ZoneId, ZonedDateTime }
import java.time.temporal.{ ChronoField, ChronoUnit }

/**
 * The `java.time` date-times of the domain (`ZonedDateTime`): the operations Joda's `DateTime` had and `java.time` lacks, with the same semantics.
 *
 * Date-times carry their zone because the planner does calendar arithmetic in the zone of a reference instant (start of day, `plusDays` across a
 * daylight-saving change). They hold milliseconds at most, like the Joda values they replace and the strings they are persisted as.
 */
object DateTimes:
  /** `instant` in `zone`, truncated to milliseconds. */
  def at(instant: Instant, zone: ZoneId): ZonedDateTime = ZonedDateTime.ofInstant(instant.truncatedTo(ChronoUnit.MILLIS), zone).nn

  extension (dateTime: ZonedDateTime)
    /** Milliseconds since the epoch. */
    def epochMilli: Long = dateTime.toInstant.nn.toEpochMilli

    /** The first instant of the calendar day of `dateTime`, in its zone (after a gap at midnight, the first valid time). */
    def startOfDay: ZonedDateTime = dateTime.toLocalDate.nn.atStartOfDay(dateTime.getZone).nn

    /** Minutes elapsed since local midnight, on the wall clock. */
    def minuteOfDay: Int = dateTime.get(ChronoField.MINUTE_OF_DAY)
end DateTimes
