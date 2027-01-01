package io.github.nicolasfara.rstmanager.customer.service

import java.util.UUID

import io.github.nicolasfara.rstmanager.customer.domain.{ CustomerError, CustomerType }
import io.github.nicolasfara.rstmanager.service.http.ApiError

import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*
import sttp.model.StatusCode

class CustomerHttpApiTest extends AnyFlatSpecLike:
  private val id: UUID = UUID.fromString("00000000-0000-0000-0000-000000000031").nn

  "CustomerHttpApi.failure" should "answer every rejection with its status and code" in:
    val answers = List(
      CustomerError.CustomerAlreadyExists,
      CustomerError.CustomerNotFound,
      CustomerError.TaxCodeDoesNotMatchCustomerType(CustomerType.Company),
      CustomerError.CustomerIdMismatch,
    ).map(error => CustomerHttpApi.failure(error, id)).map((status, body) => (status, body.code))

    answers shouldEqual List(
      (StatusCode.Conflict, "customer-already-exists"),
      (StatusCode.NotFound, "not-found"),
      (StatusCode.UnprocessableEntity, "invalid-request"),
      (StatusCode.Conflict, "customer-id-mismatch"),
    )

  it should "name the missing customer" in:
    CustomerHttpApi.failure(CustomerError.CustomerNotFound, id)._2 shouldEqual ApiError(
      "not-found",
      "Il cliente richiesto non esiste.",
      List(id.toString),
    )
end CustomerHttpApiTest
