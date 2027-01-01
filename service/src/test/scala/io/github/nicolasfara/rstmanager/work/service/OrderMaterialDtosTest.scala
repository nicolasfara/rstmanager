package io.github.nicolasfara.rstmanager.work.service

import java.time.LocalDate
import java.util.UUID

import io.github.nicolasfara.rstmanager.TestIds
import io.github.nicolasfara.rstmanager.warehouse.domain.{ Quantity, UnitOfMeasure, UnitPrice }
import io.github.nicolasfara.rstmanager.warehouse.domain.material.{ MaterialCode, MaterialDescription, MaterialId, MaterialInfo, MaterialRecord }
import io.github.nicolasfara.rstmanager.warehouse.service.MaterialApp.StoredMaterial
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.{ ScheduledManufacturing, ScheduledMaterial }
import io.github.nicolasfara.rstmanager.work.domain.order.{ Order, OrderService }
import io.github.nicolasfara.rstmanager.work.service.OrderDtos.*
import io.github.nicolasfara.rstmanager.work.service.OrderDtos.given

import cats.data.ValidatedNec
import io.circe.Json
import io.circe.parser.parse
import io.circe.syntax.*
import io.github.iltotore.iron.*
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class OrderMaterialDtosTest extends AnyFlatSpecLike:
  private val ids: TestIds = TestIds()

  private val profileId: UUID = UUID.fromString("00000000-0000-0000-0000-000000000901").nn
  private val screwsId: UUID = UUID.fromString("00000000-0000-0000-0000-000000000902").nn
  private val oldId: UUID = UUID.fromString("00000000-0000-0000-0000-000000000903").nn
  private val unknownId: UUID = UUID.fromString("00000000-0000-0000-0000-000000000904").nn
  private val manufacturingId: UUID = UUID.fromString("00000000-0000-0000-0000-000000000701").nn

  private def stored(id: UUID, code: String, unit: UnitOfMeasure, price: Long, archived: Boolean): (MaterialId, StoredMaterial) =
    val info = MaterialInfo(
      MaterialId(id),
      code.refineUnsafe[MaterialCode],
      s"Materiale $code".refineUnsafe[MaterialDescription],
      None,
      None,
      unit,
      UnitPrice.applyUnsafe(price),
      Nil,
    )
    MaterialId(id) -> StoredMaterial(
      MaterialRecord.created(info, LocalDate.parse("2026-06-01")),
      Option.when(archived)(LocalDate.parse("2026-07-01")),
    )

  private val catalog: MaterialCatalog = MaterialCatalog(
    Map(
      stored(profileId, "PRF-1", UnitOfMeasure.LinearMeters, 185000L, archived = false),
      stored(screwsId, "VIT-1", UnitOfMeasure.Pieces, 500L, archived = false),
      stored(oldId, "OLD-1", UnitOfMeasure.Kilograms, 30000L, archived = true),
    ),
  )

  private def material(id: UUID, quantity: Long, price: Long): ScheduledMaterial =
    ScheduledMaterial(MaterialId(id), Quantity.applyUnsafe(quantity), UnitPrice.applyUnsafe(price))

  private def resolve(lines: List[MaterialLineDto], current: List[ScheduledMaterial]): ValidatedNec[String, List[ScheduledMaterial]] =
    catalog.resolve("materials", lines, current)

  private def errorsOf(result: ValidatedNec[String, List[ScheduledMaterial]]): List[String] =
    result.fold(_.toChain.toList, materials => fail(s"Unexpectedly valid: $materials"))

  "MaterialCatalog" should "freeze the material's current customer price when a line has none" in:
    resolve(List(MaterialLineDto(profileId, "2.5", None), MaterialLineDto(screwsId, "12", Some("0.0400"))), Nil).toEither shouldEqual
      Right(List(material(profileId, 2500L, 185000L), material(screwsId, 12000L, 400L)))

  it should "keep the price already frozen in the manufacturing when a line has none" in:
    resolve(List(MaterialLineDto(profileId, "3", None)), List(material(profileId, 1000L, 170000L))).toEither shouldEqual
      Right(List(material(profileId, 3000L, 170000L)))

  it should "let a line already in the manufacturing keep an archived material, but not add one anew" in:
    resolve(List(MaterialLineDto(oldId, "1.25", None)), List(material(oldId, 1000L, 25000L))).toEither shouldEqual
      Right(List(material(oldId, 1250L, 25000L)))
    errorsOf(resolve(List(MaterialLineDto(oldId, "1", None)), Nil)) shouldEqual
      List("materials[0].materialId: il materiale OLD-1 è archiviato e non può essere aggiunto alla lavorazione")

  it should "report every problem of the lines, in Italian" in:
    val lines = List(
      MaterialLineDto(unknownId, "1", None),
      MaterialLineDto(screwsId, "1.5", None),
      MaterialLineDto(profileId, "0", None),
      MaterialLineDto(profileId, "abc", Some("1,5")),
    )
    errorsOf(resolve(lines, Nil)) shouldEqual List(
      s"materials[0].materialId: il materiale $unknownId non esiste",
      "materials[1].quantity: il materiale VIT-1 è gestito a unità intere (pezzi/confezioni), la quantità deve essere un numero intero",
      "materials[2].quantity: la quantità deve essere maggiore di zero",
      "materials[3].quantity: 'abc' non è un numero decimale (usa cifre e il punto '.' come separatore decimale)",
      "materials[3].unitPrice: '1,5' non è un numero decimale (usa cifre e il punto '.' come separatore decimale)",
      "materials: il materiale PRF-1 compare in più righe; indica la quantità totale in una sola riga",
    )

  "MaterialsUpdateRequest" should "become the command replacing the manufacturing's materials" in:
    MaterialsUpdateRequest(List(MaterialLineDto(profileId, "2.500", None))).toCommand(manufacturingId, catalog, Nil).toEither.map {
      case OrderService.Command.SetManufacturingMaterials(id, materials) => (id.value, materials)
      case other => fail(s"Unexpected command $other")
    } shouldEqual Right((manufacturingId, List(material(profileId, 2500L, 185000L))))

  "ManufacturingDto" should "still accept a request without materials" in:
    val json = ManufacturingDto.example.asJson.mapObject(_.remove("materials"))
    val dto = json.as[ManufacturingDto].fold(error => fail(error.getMessage), identity)

    dto.materials shouldBe None
    dto.toDomain("manufacturing", manufacturingId, MaterialCatalog.empty).map(_.info.materials).toEither shouldEqual Right(Nil)

  it should "carry its materials into the scheduled manufacturing" in:
    val dto = ManufacturingDto.example.copy(materials = Some(List(MaterialLineDto(profileId, "2", None))))
    dto.toDomain("manufacturing", manufacturingId, catalog).map(_.info.materials).toEither shouldEqual Right(
      List(material(profileId, 2000L, 185000L)),
    )
    dto.materialIds shouldEqual List(MaterialId(profileId))

  "OrderResponse" should "show the materials with the material master data and the costs" in:
    val request = OrderRequest.example.copy(manufacturings =
      List(ManufacturingDto.example.copy(materials = Some(List(MaterialLineDto(profileId, "2.5", None), MaterialLineDto(oldId, "1", Some("3")))))),
    )
    val withOld =
      MaterialCatalog(catalog.materials.updated(MaterialId(oldId), stored(oldId, "OLD-1", UnitOfMeasure.Kilograms, 0L, archived = false)._2))
    val (data, promised) = request
      .toDomain(ids.next(), "ORD-1", () => ids.next(), withOld)
      .fold(errors => fail(errors.toChain.toList.mkString), identity)
    val order = Order.InProgressOrder(data, promised)
    // The archived material is shown as archived, an unknown one by its id only.
    val materials = catalog.materials.removed(MaterialId(profileId))
    val response = OrderResponse.fromDomain(order, materials).getOrElse(fail("No response"))

    OrderResponse.materialIds(order) shouldEqual List(MaterialId(profileId), MaterialId(oldId))
    response.materialsCost shouldEqual "49.25"
    response.manufacturings.map(_.materialsCost) shouldEqual List("49.25")
    response.manufacturings.flatMap(_.materials) shouldEqual List(
      MaterialLineResponse(profileId, None, None, None, archived = false, "2.500", "18.5000", "46.25"),
      MaterialLineResponse(oldId, Some("OLD-1"), Some("Materiale OLD-1"), Some("kilograms"), archived = true, "1.000", "3.0000", "3.00"),
    )

  it should "write the new fields in JSON" in:
    val manufacturing: ScheduledManufacturing =
      ManufacturingDto.example
        .copy(materials = None)
        .toDomain("manufacturing", manufacturingId, MaterialCatalog.empty)
        .fold(_ => fail("Invalid"), identity)
    val json = ManufacturingDto.fromDomain(manufacturing, Map.empty).asJson

    json.hcursor.get[List[Json]]("materials") shouldEqual Right(Nil)
    json.hcursor.get[String]("materialsCost") shouldEqual Right("0.00")
    parse("""{"materials":[{"materialId":"00000000-0000-0000-0000-000000000901","quantity":"2","unitPrice":null}]}""")
      .flatMap(_.as[MaterialsUpdateRequest]) shouldEqual Right(MaterialsUpdateRequest(List(MaterialLineDto(profileId, "2", None))))
end OrderMaterialDtosTest
