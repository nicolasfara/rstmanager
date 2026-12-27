package io.github.nicolasfara.rstmanager.time

import java.time.LocalDate

import com.github.nscala_time.time.Imports.DateTime

/**
 * Bridge between the `java.time` calendar days and the Joda `DateTime` instants still used for timestamps, while the latter are not migrated to
 * `java.time` yet.
 */
object JodaInterop:
  extension (dateTime: DateTime)
    /** The calendar day `dateTime` falls on in its own time zone, as Joda's `toLocalDate` does. */
    def calendarDay: LocalDate = LocalDate.of(dateTime.getYear, dateTime.getMonthOfYear, dateTime.getDayOfMonth)

  extension (day: LocalDate)
    /** The same calendar day as a Joda `LocalDate`, for the date-time arithmetic still done with Joda. */
    def toJoda: org.joda.time.LocalDate = new org.joda.time.LocalDate(day.getYear, day.getMonthValue, day.getDayOfMonth)
end JodaInterop
