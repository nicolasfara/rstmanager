package io.gitbub.nicolasfara.rstmanager.api

import java.util.UUID

import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

/** The API DTO mirrors of employees and the company calendar, re-exported by [[Dtos]]. */
object HrDtos:
  // ---- Employees ---------------------------------------------------------------------------------

  final case class EmployeeContractDto(kind: String, startDate: String, endDate: Option[String], weeklyHours: Option[Int])

  final case class HoursOverrideDto(
      kind: String,
      hours: Option[Int],
      reason: Option[String],
      day: Option[String],
      startDate: Option[String],
      endDate: Option[String],
  )

  final case class EmployeeRequest(
      name: String,
      surname: String,
      contract: EmployeeContractDto,
      budgetWeeklyHours: Int,
      overrides: List[HoursOverrideDto],
  )

  final case class EmployeeResponse(
      id: UUID,
      name: String,
      surname: String,
      contract: EmployeeContractDto,
      budgetWeeklyHours: Int,
      overrides: List[HoursOverrideDto],
  )

  // ---- Company calendar --------------------------------------------------------------------------

  /**
   * A company closure (create/replace payload). `kind` is `period` (from `startDate` to `endDate`, both inclusive, sent as ISO instants like the
   * vacation overrides) or `annual` (every year on `day`/`month`); the fields of the other kind are absent. `reason` is required.
   */
  final case class ClosureRequest(
      kind: String,
      reason: String,
      startDate: Option[String],
      endDate: Option[String],
      month: Option[Int],
      day: Option[Int],
  )

  /** `GET /company-calendar/closures` entry: a [[ClosureRequest]] with its id; dates come back as `YYYY-MM-DDT00:00:00.000Z`. */
  final case class ClosureResponse(
      id: UUID,
      kind: String,
      reason: String,
      startDate: Option[String],
      endDate: Option[String],
      month: Option[Int],
      day: Option[Int],
  )

  given Codec[EmployeeContractDto] = deriveCodec
  given Codec[HoursOverrideDto] = deriveCodec
  given Codec[EmployeeRequest] = deriveCodec
  given Codec[EmployeeResponse] = deriveCodec
  given Codec[ClosureRequest] = deriveCodec
  given Codec[ClosureResponse] = deriveCodec
end HrDtos
