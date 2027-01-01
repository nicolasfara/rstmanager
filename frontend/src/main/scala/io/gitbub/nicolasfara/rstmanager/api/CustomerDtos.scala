package io.gitbub.nicolasfara.rstmanager.api

import java.util.UUID

import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

/** The API DTO mirrors of customers, re-exported by [[Dtos]]. */
object CustomerDtos:
  // ---- Customers ---------------------------------------------------------------------------------

  final case class CustomerRequest(
      name: String,
      surname: String,
      email: Option[String],
      phone: Option[String],
      street: Option[String],
      city: Option[String],
      postalCode: Option[String],
      country: Option[String],
      fiscalCode: Option[String],
      customerType: String,
      businessName: Option[String],
      pec: Option[String],
      notes: Option[String],
      boatModel: Option[String],
      boatName: Option[String],
      boatBerth: Option[String],
      port: Option[String],
  )

  final case class CustomerResponse(
      id: UUID,
      name: String,
      surname: String,
      email: Option[String],
      phone: Option[String],
      street: Option[String],
      city: Option[String],
      postalCode: Option[String],
      country: Option[String],
      fiscalCode: Option[String],
      customerType: String,
      businessName: Option[String],
      pec: Option[String],
      notes: Option[String],
      boatModel: Option[String],
      boatName: Option[String],
      boatBerth: Option[String],
      port: Option[String],
  )

  given Codec[CustomerRequest] = deriveCodec
  given Codec[CustomerResponse] = deriveCodec
end CustomerDtos
