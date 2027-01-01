package io.github.nicolasfara.rstmanager.warehouse.service

import java.time.LocalDate
import java.util.UUID

import io.github.nicolasfara.rstmanager.api.WarehouseDtos
import io.github.nicolasfara.rstmanager.service.auth.Role
import io.github.nicolasfara.rstmanager.service.http.{ ApiError, ApiSecurity, Secured }
import io.github.nicolasfara.rstmanager.warehouse.domain.*
import io.github.nicolasfara.rstmanager.warehouse.domain.material.{ MaterialId, MaterialRecord }
import io.github.nicolasfara.rstmanager.work.domain.order.OrderId
import io.github.nicolasfara.rstmanager.work.service.OrderApp

import cats.effect.IO
import cats.syntax.all.*
import sttp.tapir.*
import sttp.tapir.json.circe.*
import sttp.tapir.server.ServerEndpoint

/**
 * JSON DTOs, tapir endpoint, and http4s server logic for the material requirements of the open orders (`/warehouse/material-requirements`): what each
 * material has in stock today, what the manufacturings not completed of the orders in progress or suspended still need, what is left, and which
 * manufacturings the stock cannot cover.
 *
 * The figures are computed by the pure [[MaterialRequirements]] over the orders and materials read through the [[WarehouseConsumptionGateway]]. It is
 * a pure read: nothing is persisted, and it is computed on request only. Quantities are decimal strings with 3 decimals, in each material's unit.
 */
object MaterialRequirementsHttpApi:
  export io.github.nicolasfara.rstmanager.api.WarehouseDtos.{
    MaterialRequirementResponse,
    MaterialRequirementsResponse,
    MaterialShortageResponse,
    UnknownMaterialDemandResponse,
  }

  import ApiError.ApiFailure
  import WarehouseHttpSupport.*

  given materialRequirementResponseCompanionOps: AnyRef with
    extension (companion: WarehouseDtos.MaterialRequirementResponse.type)
      def fromDomain(requirement: MaterialRequirement, materials: Map[MaterialId, MaterialRecord]): Option[MaterialRequirementResponse] =
        materials.get(requirement.materialId).map { material =>
          MaterialRequirementResponse(
            requirement.materialId.value,
            material.info.internalCode,
            material.info.description,
            material.info.unit.wireName,
            requirement.stock.toDecimalString,
            requirement.committed.toDecimalString,
            requirement.available.toDecimalString,
          )
        }

  given materialShortageResponseCompanionOps: AnyRef with
    extension (companion: WarehouseDtos.MaterialShortageResponse.type)
      def fromDomain(shortage: MaterialShortage): MaterialShortageResponse =
        MaterialShortageResponse(
          shortage.orderId.value,
          shortage.orderNumber,
          shortage.manufacturingId.value,
          shortage.manufacturingCode,
          shortage.materialId.value,
          shortage.required.toDecimalString,
          shortage.missing.toDecimalString,
        )

  given unknownMaterialDemandResponseCompanionOps: AnyRef with
    extension (companion: WarehouseDtos.UnknownMaterialDemandResponse.type)
      def fromDomain(demand: UnknownMaterialDemand): UnknownMaterialDemandResponse =
        UnknownMaterialDemandResponse(
          demand.orderId.value,
          demand.orderNumber,
          demand.manufacturingId.value,
          demand.manufacturingCode,
          demand.materialId.value,
          demand.required.toDecimalString,
        )

  given materialRequirementsResponseCompanionOps: AnyRef with
    extension (companion: WarehouseDtos.MaterialRequirementsResponse.type)
      def fromDomain(at: LocalDate, requirements: Requirements, materials: List[MaterialRecord]): MaterialRequirementsResponse =
        val byId = materials.map(material => material.info.id -> material).toMap
        MaterialRequirementsResponse(
          formatDay(at),
          requirements.materials.flatMap(MaterialRequirementResponse.fromDomain(_, byId)),
          requirements.shortages.map(MaterialShortageResponse.fromDomain),
          requirements.unknownMaterials.map(UnknownMaterialDemandResponse.fromDomain),
        )

  given Schema[MaterialRequirementResponse] = Schema.derived
  given Schema[MaterialShortageResponse] = Schema.derived
  given Schema[UnknownMaterialDemandResponse] = Schema.derived
  given Schema[MaterialRequirementsResponse] = Schema.derived

  val requirements: Secured.SecuredEndpoint[Option[UUID], MaterialRequirementsResponse] =
    Secured.base.get
      .in("warehouse" / "material-requirements")
      .in(
        query[Option[UUID]]("excludeOrder")
          .description("Order left out of the demand: the form editing it counts its own material lines, which would otherwise be committed twice."),
      )
      .tag("Warehouse")
      .summary("Stock committed by the open orders, availability per material, and the manufacturings short of material")
      .out(jsonBody[MaterialRequirementsResponse])

  def endpoints: List[AnyEndpoint] = List(requirements)

  def routes(orders: OrderApp.Store, materials: MaterialApp.Store, security: ApiSecurity): List[ServerEndpoint[Any, IO]] =
    List(security.secure(requirements, Role.Viewer, internal)(requirementsLogic(WarehouseConsumptionGateway.fromStores(orders, materials), today)))

  /**
   * The requirements of every order of the registry against every material, with the stock at the end of `today`.
   *
   * Only the orders in progress or suspended need materials, but no read model tells them apart without loading them: the order registry lists every
   * order ever created (cancelled ones included), like the one the planning lists through `OrderApp.list`. They are therefore loaded in one batched
   * query ([[WarehouseConsumptionGateway.loadOrders]], over the cached `StreamReader`, which only fetches the events appended since the last read)
   * and [[MaterialRequirements.compute]] drops the closed ones. An index of the open orders would need a new journal namespace.
   */
  def requirementsLogic(gateway: WarehouseConsumptionGateway, today: IO[LocalDate])(
      excludeOrder: Option[UUID],
  ): IO[Either[ApiFailure, MaterialRequirementsResponse]] =
    val computed =
      for
        day <- today
        ids <- gateway.orderIds
        orders <- gateway.loadOrders(ids)
        materials <- gateway.listMaterials
      yield MaterialRequirementsResponse.fromDomain(
        day,
        MaterialRequirements.compute(orders, materials, day, excludeOrder.map(OrderId(_))),
        materials,
      )
    // An unexpected failure raises: `ApiSecurity.secure` logs it under a reference and answers 500 ([[internal]]).
    computed.map(_.asRight)
end MaterialRequirementsHttpApi
