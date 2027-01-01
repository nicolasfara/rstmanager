package io.github.nicolasfara.rstmanager.api

import io.circe.Codec
import io.circe.derivation.Configuration
import io.circe.generic.semiauto.deriveCodec

/**
 * The JSON payloads of the RST Manager REST API, with their circe codecs: the single definition of the contract, compiled for the JVM (the `service`
 * encodes responses and decodes requests with these codecs) and for Scala.js (the SPA does the opposite). Optional JSON fields are modelled as
 * [[scala.Option]].
 *
 * One file per bounded context ([[HrDtos]], [[CustomerDtos]], [[WorkDtos]], [[PlanningDtos]], [[WarehouseDtos]]), re-exported here so that `Dtos.*`
 * names every DTO; each object holds the codecs of its own DTOs, found through their implicit scope. The DTOs are plain data: the service adds its
 * conversions to and from the domain as extension methods.
 */
object Dtos:
  export HrDtos.*
  export CustomerDtos.*
  export WorkDtos.*
  export PlanningDtos.*
  export WarehouseDtos.*

  // ---- Shared / system ---------------------------------------------------------------------------

  final case class ApiError(code: String, message: String, details: List[String])
  final case class HealthResponse(status: String, service: String, docsUrl: String)

  /**
   * Derivation for responses that gained fields after their first release: an absent field decodes to its case-class default (plain `deriveCodec`
   * ignores defaults and fails on a missing non-`Option` field). Encoding is unchanged.
   */
  private[api] val withDefaults: Configuration = Configuration.default.withDefaults

  given Codec[ApiError] = deriveCodec
  given Codec[HealthResponse] = deriveCodec
end Dtos
