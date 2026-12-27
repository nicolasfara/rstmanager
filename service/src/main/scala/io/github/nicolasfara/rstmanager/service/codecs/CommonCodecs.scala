package io.github.nicolasfara.rstmanager.service.codecs

import java.time.LocalDate
import java.util.UUID

import io.github.nicolasfara.rstmanager.customer.domain.CustomerId
import io.github.nicolasfara.rstmanager.hr.domain.{ DailyHours, EmployeeId, WeeklyHours }
import io.github.nicolasfara.rstmanager.hr.domain.calendar.ClosureId
import io.github.nicolasfara.rstmanager.planning.PlanningRequestId
import io.github.nicolasfara.rstmanager.time.JodaInterop.*
import io.github.nicolasfara.rstmanager.warehouse.domain.{ Amount, Quantity, SignedQuantity, UnitPrice }
import io.github.nicolasfara.rstmanager.warehouse.domain.deliverynote.DeliveryNoteId
import io.github.nicolasfara.rstmanager.warehouse.domain.material.{ MaterialId, MovementId }
import io.github.nicolasfara.rstmanager.warehouse.domain.supplier.SupplierId
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingId
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.ScheduledManufacturingId
import io.github.nicolasfara.rstmanager.work.domain.order.OrderId
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTaskId

import cats.syntax.all.*
import com.github.nscala_time.time.Imports.*
import io.circe.{ Codec, Decoder, Encoder, KeyDecoder, KeyEncoder }

/**
 * Circe codecs shared by every entity codec: `DateTime`, calendar days (`LocalDate`), the opaque refined-int budget/effort types, and the warehouse
 * fixed-point values.
 *
 * The opaque `RefinedType` companions (`TaskDuration`, `WeeklyHours`, `DailyHours`, `Quantity`, `UnitPrice`, …) are not visible as `Int :| C` outside
 * their definition, so `iron-circe` cannot derive them; they get explicit codecs that re-validate on read. Direct `A :| C` fields are handled by the
 * `iron-circe` givens imported where needed.
 */
object CommonCodecs:
  given Codec[DateTime] = Codec.from(
    Decoder.decodeString.emap(raw => Either.catchNonFatal(DateTime.parse(raw)).leftMap(_ => s"Invalid ISO-8601 date-time: $raw")),
    Encoder.encodeString.contramap(_.toString),
  )

  /**
   * Reads a calendar day written either as `YYYY-MM-DD` or as an ISO-8601 date-time, in which case its date is taken in the offset it was written
   * with (no time-zone guess). The date-time form covers data persisted before days were modelled as dates, and the `…T00:00:00.000Z` strings the
   * frontend sends.
   */
  def parseCalendarDay(raw: String): Either[String, LocalDate] =
    Either
      .catchNonFatal(LocalDate.parse(raw))
      .orElse(Either.catchNonFatal(DateTime.parse(raw).calendarDay))
      .leftMap(_ => s"Invalid ISO-8601 date: $raw")

  /** Calendar days are written as `YYYY-MM-DD` and read with [[parseCalendarDay]]. */
  given Codec[LocalDate] = Codec.from(Decoder.decodeString.emap(parseCalendarDay), Encoder.encodeString.contramap(_.toString))

  /** Identifiers are written as their plain UUID string, exactly as before they became distinct types. */
  private def idCodec[Id](wrap: UUID => Id, unwrap: Id => UUID): Codec[Id] =
    Codec.from(Decoder.decodeUUID.map(wrap), Encoder.encodeUUID.contramap(unwrap))
  private def idKeyDecoder[Id](wrap: UUID => Id): KeyDecoder[Id] = KeyDecoder.decodeKeyUUID.map(wrap)
  private def idKeyEncoder[Id](unwrap: Id => UUID): KeyEncoder[Id] = KeyEncoder.encodeKeyUUID.contramap(unwrap)

  given Codec[CustomerId] = idCodec(CustomerId(_), _.value)
  given Codec[EmployeeId] = idCodec(EmployeeId(_), _.value)
  given Codec[OrderId] = idCodec(OrderId(_), _.value)
  given Codec[TaskId] = idCodec(TaskId(_), _.value)
  given Codec[ManufacturingId] = idCodec(ManufacturingId(_), _.value)
  given Codec[ScheduledTaskId] = idCodec(ScheduledTaskId(_), _.value)
  given Codec[ScheduledManufacturingId] = idCodec(ScheduledManufacturingId(_), _.value)
  given Codec[PlanningRequestId] = idCodec(PlanningRequestId(_), _.value)
  given Codec[SupplierId] = idCodec(SupplierId(_), _.value)
  given Codec[MaterialId] = idCodec(MaterialId(_), _.value)
  given Codec[MovementId] = idCodec(MovementId(_), _.value)
  given Codec[DeliveryNoteId] = idCodec(DeliveryNoteId(_), _.value)
  given Codec[ClosureId] = idCodec(ClosureId(_), _.value)

  // Identifiers used as JSON object keys (per-task maps).
  given KeyDecoder[TaskId] = idKeyDecoder(TaskId(_))
  given KeyEncoder[TaskId] = idKeyEncoder(_.value)
  given KeyDecoder[ScheduledTaskId] = idKeyDecoder(ScheduledTaskId(_))
  given KeyEncoder[ScheduledTaskId] = idKeyEncoder(_.value)

  given Codec[TaskDuration] = Codec.from(Decoder.decodeInt.emap(TaskDuration.either), Encoder.encodeInt.contramap(_.value))
  given Codec[WeeklyHours] = Codec.from(Decoder.decodeInt.emap(WeeklyHours.either), Encoder.encodeInt.contramap(_.value))
  given Codec[DailyHours] = Codec.from(Decoder.decodeInt.emap(DailyHours.either), Encoder.encodeInt.contramap(_.value))

  // Warehouse fixed-point values are persisted as their integer count of units (thousandths, 1e-4 euro, cents), never as decimals.
  given Codec[Quantity] = Codec.from(Decoder.decodeLong.emap(Quantity.either), Encoder.encodeLong.contramap(_.value))
  given Codec[SignedQuantity] = Codec.from(Decoder.decodeLong.emap(SignedQuantity.either), Encoder.encodeLong.contramap(_.value))
  given Codec[UnitPrice] = Codec.from(Decoder.decodeLong.emap(UnitPrice.either), Encoder.encodeLong.contramap(_.value))
  given Codec[Amount] = Codec.from(Decoder.decodeLong.emap(Amount.either), Encoder.encodeLong.contramap(_.value))
end CommonCodecs
