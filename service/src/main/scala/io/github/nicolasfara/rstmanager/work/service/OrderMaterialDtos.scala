package io.github.nicolasfara.rstmanager.work.service

import java.util.UUID

import io.github.nicolasfara.rstmanager.warehouse.domain.{ Quantity, UnitPrice }
import io.github.nicolasfara.rstmanager.warehouse.domain.material.MaterialId
import io.github.nicolasfara.rstmanager.warehouse.service.MaterialApp.StoredMaterial
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.*
import io.github.nicolasfara.rstmanager.work.domain.order.*
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.ScheduledTask.*

import cats.data.ValidatedNec
import cats.syntax.all.*
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec
import io.github.iltotore.iron.*
import sttp.tapir.Schema

/** The material lines of the order API: request lines, their resolution against the warehouse ([[MaterialCatalog]]) and the response lines. */
object OrderMaterialDtos:
  /**
   * A material line of a request: a warehouse material and the quantity used (decimal string, at most 3 decimals). A missing `unitPrice` keeps the
   * price already frozen for the material in the manufacturing, or else freezes the material's current customer price.
   */
  final case class MaterialLineDto(materialId: UUID, quantity: String, unitPrice: Option[String])

  object MaterialLineDto:
    val example: MaterialLineDto = MaterialLineDto(UUID.fromString("00000000-0000-0000-0000-000000000c01").nn, "2.500", None)

  /** Replaces the materials of a manufacturing. */
  final case class MaterialsUpdateRequest(materials: List[MaterialLineDto]):
    def materialIds: List[MaterialId] = materials.map(line => MaterialId(line.materialId)).distinct

    def toCommand(manufacturingId: UUID, catalog: MaterialCatalog, current: List[ScheduledMaterial]): ValidatedNec[String, OrderService.Command] =
      catalog
        .resolve("materials", materials, current)
        .map(OrderService.Command.SetManufacturingMaterials(ScheduledManufacturingId(manufacturingId), _))

  object MaterialsUpdateRequest:
    val example: MaterialsUpdateRequest =
      MaterialsUpdateRequest(
        List(MaterialLineDto.example, MaterialLineDto(UUID.fromString("00000000-0000-0000-0000-000000000c02").nn, "4", Some("12.5000"))),
      )

  /**
   * The warehouse materials named by the material lines of a request, as loaded by the service (active and archived ones).
   *
   * Turns the lines into [[ScheduledMaterial]]s, reporting every problem in Italian: an unknown material, an archived material added anew (a line
   * already in the manufacturing may keep it), a zero or malformed quantity, decimals for a material counted in pieces, a malformed price, a material
   * in more than one line.
   */
  final case class MaterialCatalog(materials: Map[MaterialId, StoredMaterial]):
    /** The lines at `path` (`materials`, `manufacturings[0].materials`, …), against the manufacturing's `current` materials. */
    def resolve(path: String, lines: List[MaterialLineDto], current: List[ScheduledMaterial]): ValidatedNec[String, List[ScheduledMaterial]] =
      val currentByMaterial = current.map(material => material.materialId -> material).toMap
      val resolved =
        lines.zipWithIndex.traverse((line, index) => resolveLine(s"$path[$index]", line, currentByMaterial.get(MaterialId(line.materialId))))
      resolved <* distinct(path, lines.map(_.materialId))

    /**
     * The per-unit material lines of a catalog manufacturing at `path`, as `(material, quantity)` pairs: the same checks as [[resolve]] without the
     * price. A material in `kept` (already in the template) may stay archived or unknown; a new line must name an active material.
     */
    def resolveQuantities(path: String, lines: List[(UUID, String)], kept: Set[MaterialId]): ValidatedNec[String, List[(MaterialId, Quantity)]] =
      val resolved = lines.zipWithIndex.traverse { case ((rawId, rawQuantity), index) =>
        val linePath = s"$path[$index]"
        val materialId = MaterialId(rawId)
        (material(linePath, materialId, kept.contains(materialId)), quantity(linePath, rawQuantity)).tupled.andThen { (stored, used) =>
          counted(linePath, materialId, stored, used).as(materialId -> used)
        }
      }
      resolved <* distinct(path, lines.map(_._1))

    private def resolveLine(path: String, line: MaterialLineDto, kept: Option[ScheduledMaterial]): ValidatedNec[String, ScheduledMaterial] =
      val materialId = MaterialId(line.materialId)
      (material(path, materialId, kept.isDefined), quantity(path, line.quantity), price(path, line.unitPrice)).tupled.andThen {
        (stored, used, explicitPrice) =>
          val unitPrice = explicitPrice.orElse(kept.map(_.unitPrice)).orElse(stored.map(_.info.customerPrice))
          counted(path, materialId, stored, used).andThen { _ =>
            unitPrice
              .toValidNec(s"$path.unitPrice: indica il prezzo unitario del materiale ${label(materialId)}")
              .map(ScheduledMaterial(materialId, used, _))
          }
      }

    /** Each material in one line only. */
    private def distinct(path: String, ids: List[UUID]): ValidatedNec[String, Unit] =
      ids.groupBy(identity).collect { case (id, occurrences) if occurrences.size > 1 => id }.toList.sortBy(_.toString).traverse_ { id =>
        s"$path: il materiale ${label(MaterialId(id))} compare in più righe; indica la quantità totale in una sola riga".invalidNec[Unit]
      }

    /** The materials of the catalog counted in whole units (pieces, packs): a rescaled quantity of theirs is rounded up to a whole unit. */
    def wholeUnitMaterials: Set[MaterialId] = materials.collect { case (id, stored) if !stored.info.unit.allowsFractions => id }.toSet

    /** A material counted in whole units (pieces, packs) takes a whole quantity. */
    private def counted(path: String, materialId: MaterialId, stored: Option[StoredMaterial], used: Quantity): ValidatedNec[String, Unit] =
      if stored.forall(_.info.unit.allowsFractions) || used.isWhole then ().validNec
      else
        s"$path.quantity: il materiale ${label(materialId)} è gestito a unità intere (pezzi/confezioni), la quantità deve essere un numero intero".invalidNec

    /** The material of a line: it must exist and be active, unless the line is `kept` from the current materials (which keeps archived materials). */
    private def material(path: String, materialId: MaterialId, kept: Boolean): ValidatedNec[String, Option[StoredMaterial]] =
      materials.get(materialId) match
        case Some(stored) if stored.archived && !kept =>
          s"$path.materialId: il materiale ${label(materialId)} è archiviato e non può essere aggiunto alla lavorazione".invalidNec
        case Some(stored) => Some(stored).validNec
        case None if kept => None.validNec
        case None => s"$path.materialId: il materiale ${materialId.value} non esiste".invalidNec

    private def quantity(path: String, raw: String): ValidatedNec[String, Quantity] =
      Quantity
        .fromDecimalString(raw)
        .leftMap(message => s"$path.quantity: $message")
        .flatMap(value => Either.cond(value.value > 0L, value, s"$path.quantity: la quantità deve essere maggiore di zero"))
        .toValidatedNec

    private def price(path: String, raw: Option[String]): ValidatedNec[String, Option[UnitPrice]] =
      raw.map(_.trim.nn).filter(_.nonEmpty).traverse(UnitPrice.fromDecimalString(_).leftMap(message => s"$path.unitPrice: $message").toValidatedNec)

    private def label(materialId: MaterialId): String = materials.get(materialId).fold(materialId.value.toString)(_.info.internalCode)
  end MaterialCatalog

  object MaterialCatalog:
    /** No material: only requests without materials pass. */
    val empty: MaterialCatalog = MaterialCatalog(Map.empty)

  /** A material line of a manufacturing, with the material master data as the warehouse knows it now (none when it is not known). */
  final case class MaterialLineResponse(
      materialId: UUID,
      internalCode: Option[String],
      description: Option[String],
      unit: Option[String],
      archived: Boolean,
      quantity: String,
      unitPrice: String,
      lineCost: String,
  )

  object MaterialLineResponse:
    def fromDomain(material: ScheduledMaterial, materials: Map[MaterialId, StoredMaterial]): MaterialLineResponse =
      val stored = materials.get(material.materialId)
      MaterialLineResponse(
        material.materialId.value,
        stored.map(_.info.internalCode),
        stored.map(_.info.description),
        stored.map(_.info.unit.wireName),
        stored.exists(_.archived),
        material.quantity.toDecimalString,
        material.unitPrice.toDecimalString,
        material.lineCost.toDecimalString,
      )

  given Codec[MaterialLineDto] = deriveCodec
  given Codec[MaterialsUpdateRequest] = deriveCodec
  given Codec[MaterialLineResponse] = deriveCodec

  given Schema[MaterialLineDto] = Schema.derived
  given Schema[MaterialsUpdateRequest] = Schema.derived
  given Schema[MaterialLineResponse] = Schema.derived
end OrderMaterialDtos
