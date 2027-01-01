package io.gitbub.nicolasfara.rstmanager.api

import io.circe.Codec
import io.circe.derivation.Configuration
import io.circe.generic.semiauto.deriveCodec

/**
 * DTOs mirroring the RST Manager REST API JSON payloads.
 *
 * These duplicate the shapes defined in the `service` module on purpose: the frontend is a Scala.js module and cannot link against the JVM
 * `domain`/`service` classes, so the JSON contract is restated here with circe codecs. Optional JSON fields are modelled as [[scala.Option]].
 *
 * One file per bounded context ([[HrDtos]], [[CustomerDtos]], [[WorkDtos]], [[PlanningDtos]], [[WarehouseDtos]]), re-exported here so that `Dtos.*`
 * names every DTO; each object holds the codecs of its own DTOs, found through their implicit scope.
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
