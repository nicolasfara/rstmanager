package io.github.nicolasfara.rstmanager.hr.service

import java.util.UUID

import io.github.nicolasfara.rstmanager.hr.domain.EmployeeError
import io.github.nicolasfara.rstmanager.hr.domain.calendar.CompanyCalendarError
import io.github.nicolasfara.rstmanager.service.http.ApiError

import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*
import sttp.model.StatusCode

class EmployeeHttpApiTest extends AnyFlatSpecLike:
  private val id: UUID = UUID.fromString("00000000-0000-0000-0000-000000000032").nn

  "EmployeeHttpApi.failure" should "answer every rejection with its status and code" in:
    val answers = List(
      EmployeeError.EmployeeAlreadyExists,
      EmployeeError.EmployeeNotFound,
      EmployeeError.ConflictingHoursOverrides,
      EmployeeError.EmployeeIdMismatch,
    ).map(error => EmployeeHttpApi.failure(error, id)).map((status, body) => (status, body.code))

    answers shouldEqual List(
      (StatusCode.Conflict, "employee-already-exists"),
      (StatusCode.NotFound, "not-found"),
      (StatusCode.UnprocessableEntity, "invalid-request"),
      (StatusCode.Conflict, "employee-id-mismatch"),
    )
    EmployeeHttpApi.failure(EmployeeError.EmployeeNotFound, id)._2 shouldEqual ApiError(
      "not-found",
      "Il dipendente richiesto non esiste.",
      List(id.toString),
    )

  "CompanyCalendarHttpApi.failure" should "answer every rejection with its status and code" in:
    val answers = List(CompanyCalendarError.ClosureNotFound, CompanyCalendarError.ClosureAlreadyExists, CompanyCalendarError.OverlappingClosures)
      .map(error => CompanyCalendarHttpApi.failure(error, id))
      .map((status, body) => (status, body.code))

    answers shouldEqual List(
      (StatusCode.NotFound, "not-found"),
      (StatusCode.Conflict, "closure-already-exists"),
      (StatusCode.Conflict, "overlapping-closures"),
    )
end EmployeeHttpApiTest
