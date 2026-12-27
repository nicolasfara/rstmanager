package io.github.nicolasfara.rstmanager.service.codecs

import java.time.{ ZoneId, ZoneOffset, ZonedDateTime }

import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class CommonCodecsTest extends AnyFlatSpecLike:
  private def roundTrip(raw: String): Either[String, String] = CommonCodecs.parseDateTime(raw).map(CommonCodecs.formatDateTime)

  "Date-times" should "be written back exactly as Joda-Time wrote them, in their own offset" in:
    roundTrip("2026-06-15T09:30:00.000+02:00") shouldEqual Right("2026-06-15T09:30:00.000+02:00")
    roundTrip("2026-01-15T09:30:00.000+01:00") shouldEqual Right("2026-01-15T09:30:00.000+01:00")
    roundTrip("2026-06-15T00:00:00.000Z") shouldEqual Right("2026-06-15T00:00:00.000Z")

  it should "write milliseconds and seconds even when they are zero, and UTC as Z" in:
    CommonCodecs.formatDateTime(ZonedDateTime.of(2026, 6, 15, 9, 30, 0, 0, ZoneOffset.UTC).nn) shouldEqual "2026-06-15T09:30:00.000Z"
    CommonCodecs.formatDateTime(ZonedDateTime.of(2026, 6, 15, 9, 30, 0, 0, ZoneId.of("Europe/Rome")).nn) shouldEqual "2026-06-15T09:30:00.000+02:00"

  it should "read the shapes the Joda-Time parser accepted, without an offset in UTC" in:
    roundTrip("2026-06-15T09:30Z") shouldEqual Right("2026-06-15T09:30:00.000Z")
    roundTrip("2026-06-15T09:30:00") shouldEqual Right("2026-06-15T09:30:00.000Z")
    roundTrip("2026-06-15") shouldEqual Right("2026-06-15T00:00:00.000Z")

  it should "keep milliseconds at most" in:
    roundTrip("2026-06-15T09:30:00.123456789Z") shouldEqual Right("2026-06-15T09:30:00.123Z")

  it should "reject what is not a date-time" in:
    CommonCodecs.parseDateTime("not a date").isLeft shouldBe true
end CommonCodecsTest
