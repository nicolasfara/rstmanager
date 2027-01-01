package io.gitbub.nicolasfara.rstmanager.api

import java.util.UUID

import io.circe.Codec
import io.circe.derivation.ConfiguredCodec
import io.circe.generic.semiauto.deriveCodec
import io.gitbub.nicolasfara.rstmanager.api.Dtos.withDefaults

/**
 * The API DTO mirrors of the warehouse (suppliers, materials, stock movements, delivery notes, reports, material requirements), re-exported by
 * [[Dtos]].
 */
object WarehouseDtos:
  // ---- Warehouse ---------------------------------------------------------------------------------

  /** Supplier registry entry (create/replace payload). Blank optional values are sent as absent; the server trims and normalizes them. */
  final case class SupplierRequest(
      name: String,
      vatNumber: Option[String],
      email: Option[String],
      phone: Option[String],
      address: Option[String],
      notes: Option[String],
  )

  final case class SupplierResponse(
      id: UUID,
      name: String,
      vatNumber: Option[String],
      email: Option[String],
      phone: Option[String],
      address: Option[String],
      notes: Option[String],
  )

  /**
   * A manufacturer part number of a material, bought from `supplierId`: the same shape in requests and responses. `expectedUnitCost` (4 decimals) is
   * the expected purchase price, prefilled as the unit cost of a delivery note line; absent when unknown (and in payloads predating it).
   */
  final case class MpnDto(code: String, supplierId: UUID, description: Option[String], expectedUnitCost: Option[String] = None)

  /**
   * Material registry entry (create/replace payload). `unit` is the wire name (`pieces`, `linear_meters`, `square_meters`, `kilograms`, `packs`);
   * `customerPrice` a canonical decimal string with `.` and up to 4 decimals (see `WarehouseFormats.parseDecimal`).
   */
  final case class MaterialRequest(
      internalCode: String,
      description: String,
      materialType: Option[String],
      notes: Option[String],
      unit: String,
      customerPrice: String,
      mpns: List[MpnDto],
  )

  /** A supplier of the material, derived from its MPNs; `active` is false for a supplier deleted after the MPN was added. */
  final case class MaterialSupplierDto(id: UUID, name: String, active: Boolean)

  /**
   * Stock of a material on a day: signed quantity with 3 decimals (negative only as an anomaly), the highest unit cost recorded so far (4 decimals),
   * the value `quantity × maxUnitCost` (2 decimals; absent while no cost is known), and the total spent on purchases up to that day.
   */
  final case class StockDto(quantity: String, maxUnitCost: Option[String], value: Option[String], purchasedTotal: String, negative: Boolean)

  /** A material as read back: prices with exactly 4 decimals (`"18.5000"`), days as `YYYY-MM-DD`, `stock` as of today. */
  final case class MaterialResponse(
      id: UUID,
      internalCode: String,
      description: String,
      materialType: Option[String],
      notes: Option[String],
      unit: String,
      customerPrice: String,
      mpns: List[MpnDto],
      suppliers: List[MaterialSupplierDto],
      createdOn: String,
      archived: Boolean,
      archivedOn: Option[String],
      stock: StockDto,
  )

  /**
   * Outcome of a bulk material import from an Excel workbook (Admin). On a dry run nothing is saved and the lists say what an upload would do:
   * `created` are the internal codes of the new materials, `skipped` the codes already present among the active materials (left untouched),
   * `newSuppliers` the names of the suppliers created on the fly, and `mpns` the number of MPNs of the new materials. A material with a problem in
   * any of its rows is not loaded: its code is in `ignored`, and `problems` lists every problem by row (`"Riga N, COLONNA: …"`). Codes are sorted;
   * `ignored` and `problems` default to empty for responses predating them.
   */
  final case class MaterialImportResponse(
      dryRun: Boolean,
      created: List[String],
      skipped: List[String],
      newSuppliers: List[String],
      mpns: Int,
      ignored: List[String] = Nil,
      problems: List[String] = Nil,
  )

  /** The changes a bulk update makes to one material: `changes` are Italian human-readable lines (`"Prezzo cliente 10,00 → 10,50"`). */
  final case class MaterialChangeDto(code: String, description: String, changes: List[String] = Nil)

  /**
   * Outcome of a bulk update of existing materials from the update workbook (Admin). On a dry run nothing is saved and the fields say what an upload
   * would do: `updated` materials with at least one change, of which `adjusted` also get a stock adjustment, `unchanged` materials identical to the
   * file. `unknown` are the codes not found among the active materials (ignored), `ignored` the codes left out for a problem in any of their rows,
   * `problems` every problem by row, `changes` the changes of each updated material. The lists default to empty, as in [[MaterialImportResponse]].
   */
  final case class MaterialBulkUpdateResponse(
      dryRun: Boolean,
      updated: Int,
      adjusted: Int,
      unchanged: Int,
      unknown: List[String] = Nil,
      ignored: List[String] = Nil,
      problems: List[String] = Nil,
      changes: List[MaterialChangeDto] = Nil,
  )

  // ---- Warehouse: stock movements ----------------------------------------------------------------
  // Quantities are decimal strings with 3 decimals, unit costs with 4, amounts with 2; days are `YYYY-MM-DD`. An omitted `on` is "today" server-side.

  /** A purchase under one of the material's MPNs (Operator). */
  final case class PurchaseRequest(mpnCode: String, supplierId: UUID, quantity: String, unitCost: String, on: Option[String], note: Option[String])

  /** Stock taken out by hand (Operator); refused with 409 `insufficient-stock` when the balance would go below zero on `on` or later. */
  final case class UnloadRequest(quantity: String, on: Option[String], reason: String)

  /** A signed correction of the stock (Operator); `unitCost` only for a positive `delta` (it then counts as a price point). */
  final case class AdjustmentRequest(delta: String, unitCost: Option[String], on: Option[String], reason: String)

  /** The movement just recorded and the material with its updated stock. */
  final case class MovementRecordedResponse(movementId: UUID, material: MaterialResponse)

  /**
   * A movement in the list: `kind` is `purchase`, `unload`, `adjustment`, or `consumption` (automatic consumption by an order manufacturing: an
   * outflow, or its reversal when `delta` is positive); `quantity` the magnitude, `delta` the signed change, `value` the signed value (absent without
   * a cost), `balance` the running balance after it (a voided movement leaves it unchanged). A consumption names its `orderId`/`manufacturingId`,
   * with the order number and manufacturing code when the server can still resolve them; the four are absent for the other kinds. A purchase loaded
   * by a delivery note names it (`deliveryNoteId`/`deliveryNoteNumber`): it is corrected by editing the delivery note, never voided by hand.
   */
  final case class MovementResponse(
      id: UUID,
      sequence: Int,
      kind: String,
      on: String,
      quantity: String,
      delta: String,
      unitCost: Option[String],
      value: Option[String],
      supplier: Option[MaterialSupplierDto],
      mpnCode: Option[String],
      reason: Option[String],
      note: Option[String],
      voided: Boolean,
      voidedOn: Option[String],
      voidReason: Option[String],
      balance: String,
      orderId: Option[UUID] = None,
      manufacturingId: Option[UUID] = None,
      orderNumber: Option[String] = None,
      manufacturingCode: Option[String] = None,
      deliveryNoteId: Option[UUID] = None,
      deliveryNoteNumber: Option[String] = None,
  )

  /** The movements of a material from `from` to `to` (inclusive, both optional) with the balance before the first day and after the last. */
  final case class MovementsResponse(
      materialId: UUID,
      unit: String,
      from: Option[String],
      to: Option[String],
      openingBalance: String,
      closingBalance: String,
      movements: List[MovementResponse],
  )

  // ---- Warehouse: delivery notes (DDT) ----------------------------------------------------------

  /**
   * A line of a delivery note request: `quantity` (3 decimals) of `materialId` bought under `mpnCode` of the note's supplier at `unitCost` (4
   * decimals). With `newMpn` the code is not an MPN of the material yet: the server adds it, with the line cost as its expected price.
   */
  final case class DeliveryNoteLineRequest(materialId: UUID, mpnCode: String, newMpn: Boolean, quantity: String, unitCost: String)

  /** Registers (`POST`) or replaces (`PUT`) a delivery note: header (`date` as `YYYY-MM-DD`) and at least one line (Operator). */
  final case class DeliveryNoteRequest(number: String, date: String, supplierId: UUID, note: Option[String], lines: List[DeliveryNoteLineRequest])

  /** `POST /warehouse/delivery-notes/{id}/cancel` (Admin): the stock it loaded is removed; `reason` must not be blank. */
  final case class CancelDeliveryNoteRequest(reason: String)

  /** A line as read back, with the material master data and `total` (2 decimals); `applied` is false while its stock load is still pending. */
  final case class DeliveryNoteLineResponse(
      materialId: UUID,
      internalCode: String,
      description: String,
      unit: String,
      mpnCode: String,
      quantity: String,
      unitCost: String,
      total: String,
      applied: Boolean,
  )

  /** A delivery note as read back: `status` is `registered` or `cancelled`; days as `YYYY-MM-DD`; `total` the sum of the line totals. */
  final case class DeliveryNoteResponse(
      id: UUID,
      number: String,
      date: String,
      supplierId: UUID,
      supplierName: String,
      supplierActive: Boolean,
      note: Option[String],
      status: String,
      registeredOn: String,
      changedOn: Option[String],
      cancelledOn: Option[String],
      cancelReason: Option[String],
      lines: List[DeliveryNoteLineResponse],
      total: String,
  )

  // ---- Warehouse: reports ------------------------------------------------------------------------

  /** A material in the state of a day, with the customer price in effect on that day and its stock at the end of it. */
  final case class StateRowResponse(
      materialId: UUID,
      internalCode: String,
      description: String,
      materialType: Option[String],
      notes: Option[String],
      unit: String,
      customerPrice: Option[String],
      stock: StockDto,
      archived: Boolean,
      suppliers: List[MaterialSupplierDto],
      mpns: List[MpnDto],
  )

  final case class StateTotalsResponse(materials: Int, value: String, purchasedTotal: String, negativeMaterials: Int, unvaluedMaterials: Int)

  /** `GET /warehouse/state?at=`: the warehouse at the end of day `at`. */
  final case class WarehouseStateResponse(at: String, rows: List[StateRowResponse], totals: StateTotalsResponse)

  /** Quantities in and out (non-negative) and their difference, in one unit of measure. */
  final case class UnitFlowResponse(unit: String, quantityIn: String, quantityOut: String, net: String)

  /** Totals of a period: `net = inValue - outValue`; `purchaseValue` is the part of `inValue` bought from suppliers. */
  final case class FlowTotalsResponse(inValue: String, outValue: String, net: String, purchaseValue: String, quantities: List[UnitFlowResponse])

  /** One ISO week (from Monday; `label` like `2026-W43`) or month (`2026-10`); `from`/`to` are the days counted, clipped to the period. */
  final case class FlowBucketResponse(start: String, label: String, from: String, to: String, totals: FlowTotalsResponse)

  /** `GET /warehouse/flows?from&to&granularity`. */
  final case class FlowReportResponse(from: String, to: String, granularity: String, buckets: List[FlowBucketResponse], totals: FlowTotalsResponse)

  /** What was bought under one MPN of one material. */
  final case class MpnSpendResponse(
      materialId: UUID,
      internalCode: String,
      description: String,
      mpnCode: String,
      unit: String,
      quantity: String,
      amount: String,
      purchases: Int,
  )

  /** What was bought from one supplier (`active` is false once the supplier is deleted). */
  final case class SupplierSpendResponse(
      supplierId: UUID,
      name: String,
      active: Boolean,
      amount: String,
      purchases: Int,
      mpns: List[MpnSpendResponse],
  )

  /** `GET /warehouse/supplier-spend?from&to`. */
  final case class SupplierSpendReportResponse(from: String, to: String, total: String, suppliers: List[SupplierSpendResponse])

  // ---- Warehouse: material requirements ---------------------------------------------------------

  /** Stock today, demand of the open orders and what is left of one material (`stock`/`available` may be negative; 3-decimal strings). */
  final case class MaterialRequirementResponse(
      materialId: UUID,
      internalCode: String,
      description: String,
      unit: String,
      stock: String,
      committed: String,
      available: String,
  )

  /** A manufacturing the stock of a material cannot cover: `missing` (at most `required`) has to be ordered. */
  final case class MaterialShortageResponse(
      orderId: UUID,
      orderNumber: String,
      manufacturingId: UUID,
      manufacturingCode: String,
      materialId: UUID,
      required: String,
      missing: String,
  )

  /** A material line of an open order naming a material the warehouse does not know. */
  final case class UnknownMaterialDemandResponse(
      orderId: UUID,
      orderNumber: String,
      manufacturingId: UUID,
      manufacturingCode: String,
      materialId: UUID,
      required: String,
  )

  /** `GET /warehouse/material-requirements?excludeOrder=`: the requirements of the open orders on day `at`. */
  final case class MaterialRequirementsResponse(
      at: String,
      materials: List[MaterialRequirementResponse],
      shortages: List[MaterialShortageResponse],
      unknownMaterials: List[UnknownMaterialDemandResponse],
  )

  given Codec[SupplierRequest] = deriveCodec
  given Codec[SupplierResponse] = deriveCodec
  given Codec[MpnDto] = ConfiguredCodec.derived(using withDefaults)
  given Codec[MaterialRequest] = deriveCodec
  given Codec[MaterialSupplierDto] = deriveCodec
  given Codec[StockDto] = deriveCodec
  given Codec[MaterialResponse] = deriveCodec
  given Codec[MaterialImportResponse] = ConfiguredCodec.derived(using withDefaults)
  given Codec[MaterialChangeDto] = ConfiguredCodec.derived(using withDefaults)
  given Codec[MaterialBulkUpdateResponse] = ConfiguredCodec.derived(using withDefaults)
  given Codec[PurchaseRequest] = deriveCodec
  given Codec[UnloadRequest] = deriveCodec
  given Codec[AdjustmentRequest] = deriveCodec
  given Codec[MovementRecordedResponse] = deriveCodec
  given Codec[MovementResponse] = ConfiguredCodec.derived(using withDefaults)
  given Codec[MovementsResponse] = deriveCodec
  given Codec[DeliveryNoteLineRequest] = deriveCodec
  given Codec[DeliveryNoteRequest] = deriveCodec
  given Codec[CancelDeliveryNoteRequest] = deriveCodec
  given Codec[DeliveryNoteLineResponse] = deriveCodec
  given Codec[DeliveryNoteResponse] = deriveCodec
  given Codec[StateRowResponse] = deriveCodec
  given Codec[StateTotalsResponse] = deriveCodec
  given Codec[WarehouseStateResponse] = deriveCodec
  given Codec[UnitFlowResponse] = deriveCodec
  given Codec[FlowTotalsResponse] = deriveCodec
  given Codec[FlowBucketResponse] = deriveCodec
  given Codec[FlowReportResponse] = deriveCodec
  given Codec[MpnSpendResponse] = deriveCodec
  given Codec[SupplierSpendResponse] = deriveCodec
  given Codec[SupplierSpendReportResponse] = deriveCodec
  given Codec[MaterialRequirementResponse] = deriveCodec
  given Codec[MaterialShortageResponse] = deriveCodec
  given Codec[UnknownMaterialDemandResponse] = deriveCodec
  given Codec[MaterialRequirementsResponse] = deriveCodec
end WarehouseDtos
