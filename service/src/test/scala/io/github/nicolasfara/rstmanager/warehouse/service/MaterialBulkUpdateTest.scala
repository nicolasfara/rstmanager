package io.github.nicolasfara.rstmanager.warehouse.service

import java.io.ByteArrayOutputStream
import java.util.UUID

import io.github.nicolasfara.rstmanager.warehouse.domain.{ SignedQuantity, UnitOfMeasure, UnitPrice }
import io.github.nicolasfara.rstmanager.warehouse.domain.material.*
import io.github.nicolasfara.rstmanager.warehouse.domain.supplier.{ Supplier, SupplierId }
import io.github.nicolasfara.rstmanager.warehouse.service.MaterialBulkUpdate.*
import io.github.nicolasfara.rstmanager.warehouse.service.MaterialHttpApi.{ MaterialBulkUpdateResponse, MaterialChangeDto }
import io.github.nicolasfara.rstmanager.warehouse.service.MaterialImport.{ ImportRow, Problem }

import cats.data.ValidatedNec
import cats.effect.IO
import cats.effect.unsafe.implicits.global
import com.github.nscala_time.time.Imports.LocalDate
import io.circe.parser.decode
import io.circe.syntax.*
import io.github.iltotore.iron.autoRefine
import org.dhatim.fastexcel.Workbook
import org.http4s.{ AuthScheme, Credentials, Headers, MediaType, Method, Request, Uri }
import org.http4s.headers.{ `Content-Type`, Authorization }
import org.http4s.implicits.*
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*
import sttp.tapir.server.http4s.Http4sServerInterpreter

class MaterialBulkUpdateTest extends AnyFlatSpecLike:
  private val today: LocalDate = LocalDate.parse("2026-11-27")
  private val created: LocalDate = LocalDate.parse("2026-11-02")

  /** A cell written in a test workbook. */
  private enum X derives CanEqual:
    case S(text: String)
    case N(value: Double)
    case Blank

  private val headers: List[String] =
    List(
      "CODICE",
      "UNITA' DI MISURA",
      "DESCRIZIONE",
      "TIPOLOGIA",
      "PREZZO CLIENTE",
      "NOTE",
      "GIACENZA",
      "FORNITORE",
      "CODICE MPN",
      "DESCRIZIONE FORNITORE",
      "PREZZO FORNITORE",
    )

  private def workbook(header: List[String], rows: List[List[X]]): Array[Byte] =
    val out = new ByteArrayOutputStream()
    val book = new Workbook(out, "rstmanager-test", "1.0")
    val sheet = book.newWorksheet("aggiornamento")
    header.zipWithIndex.foreach((text, column) => sheet.value(0, column, text))
    rows.zipWithIndex.foreach { (cells, index) =>
      cells.zipWithIndex.foreach {
        case (X.S(text), column) => sheet.value(index + 1, column, text)
        case (X.N(value), column) => sheet.value(index + 1, column, java.lang.Double.valueOf(value))
        case (X.Blank, _) => ()
      }
    }
    book.finish()
    out.toByteArray.nn

  private def s(text: String): X = if text.isEmpty then X.Blank else X.S(text)

  /** A row without MPN in the template column order; blank strings are blank cells. */
  private def row(code: String, unit: String, description: String, kind: String, price: X, notes: String, stock: X): List[X] =
    mpnRow(code, unit, description, kind, price, notes, stock, "", "", "", X.Blank)

  /** A row in the template column order; blank strings are blank cells. */
  private def mpnRow(
      code: String,
      unit: String,
      description: String,
      kind: String,
      price: X,
      notes: String,
      stock: X,
      supplier: String,
      mpn: String,
      supplierDescription: String,
      supplierPrice: X,
  ): List[X] =
    List(s(code), s(unit), s(description), s(kind), price, s(notes), stock, s(supplier), s(mpn), s(supplierDescription), supplierPrice)

  private def valid[A](value: ValidatedNec[String, A]): A = value.fold(errors => fail(errors.toChain.toList.mkString(", ")), identity)

  private def supplier(n: Int, name: String): Supplier =
    valid(Supplier.createSupplier(SupplierId(new UUID(0L, 300L + n)), name, None, None, None, None, None))

  private val nautea: Supplier = supplier(1, "Nautea")
  private val rigging: Supplier = supplier(2, "Boat Rigging")
  private val gone: Supplier = supplier(3, "Fornitore Chiuso")

  private def mpn(code: String, supplier: Supplier, description: Option[String], cost: Option[Long]): Mpn =
    valid(Mpn.createMpn(code, supplier.id, description, cost.map(UnitPrice.applyUnsafe(_))))

  private def info(
      n: Long,
      code: String,
      unit: UnitOfMeasure,
      price: Long,
      mpns: List[Mpn],
      kind: Option[String],
      notes: Option[String],
  ): MaterialInfo =
    valid(
      MaterialInfo.createMaterialInfo(
        MaterialId(new UUID(0L, 400L + n)),
        code,
        s"Materiale $code",
        kind,
        notes,
        unit,
        UnitPrice.applyUnsafe(price),
        mpns,
      ),
    )

  /** The record of `material` created on [[created]], with `stock` (thousandths) brought in by an adjustment, as the fold builds it. */
  private def record(material: MaterialInfo, stock: Long): MaterialRecord =
    val fresh = MaterialRecord.created(material, created)
    if stock == 0L then fresh
    else
      MaterialAggregate
        .Active(fresh)
        .adjust(MovementId(new UUID(9L, 400L + stock)), SignedQuantity.applyUnsafe(stock), None, "Inventario", created, created)
        .toEither match
        case Right(MaterialAggregate.Active(stocked)) => stocked
        case other => fail(s"Unexpected $other")

  private val telo: MaterialRecord =
    record(
      info(
        1,
        "TELO",
        UnitOfMeasure.LinearMeters,
        100000L,
        List(mpn("AC-152", nautea, Some("Acrylic 152"), Some(35000L)), mpn("AC-160", rigging, None, None)),
        Some("Tessuti"),
        Some("Per capottine"),
      ),
      40000L,
    )
  private val vite: MaterialRecord =
    record(info(2, "VITE", UnitOfMeasure.Pieces, 2500L, List(mpn("V-1", gone, None, Some(1000L))), None, None), 40000L)
  private val nuovo: MaterialRecord = record(info(3, "NUOVO", UnitOfMeasure.Pieces, 1000L, Nil, None, None), 0L)

  private val materials = List(telo, vite, nuovo)

  private def context(rows: List[ImportRow]): UpdateContext =
    UpdateContext(
      today,
      materials,
      List(nautea, rigging),
      Map(nautea.id -> "Nautea", rigging.id -> "Boat Rigging", gone.id -> "Fornitore Chiuso"),
      codes(rows).zipWithIndex.map((code, n) => code -> MovementId(new UUID(5L, n.toLong))).toMap,
    )

  private def rowsOf(bytes: Array[Byte]): List[ImportRow] = readSheet(bytes).fold(problems => fail(problems.toString), identity)

  private def planOf(rows: List[List[X]]): UpdatePlan =
    val read = rowsOf(workbook(headers, rows))
    MaterialBulkUpdate.plan(read, context(read))

  private def planned(rows: List[List[X]]): UpdatePlan =
    val plan = planOf(rows)
    if plan.problems.nonEmpty then fail(plan.problems.map(_.message).mkString("\n")) else plan

  private def problems(rows: List[List[X]]): List[String] =
    val plan = planOf(rows)
    if plan.problems.isEmpty then fail(s"Unexpectedly valid: $plan") else plan.problems.map(_.message)

  /** The rows of TELO as the template writes them, with `price` and `stock` in place of the stored ones. */
  private def teloRows(price: X, stock: X): List[List[X]] =
    List(
      mpnRow("TELO", "mt", "Materiale TELO", "Tessuti", price, "Per capottine", stock, "Nautea", "AC-152", "Acrylic 152", X.N(3.5)),
      mpnRow("TELO", "mt", "Materiale TELO", "Tessuti", price, "Per capottine", stock, "Boat Rigging", "AC-160", "", X.Blank),
    )

  private def update(plan: UpdatePlan, code: String): PlannedUpdate =
    plan.updates.find(_.code == code).getOrElse(fail(s"No update of $code in $plan"))

  "readSheet" should "require GIACENZA, while the import does not" in:
    val withoutStock = workbook(headers.filterNot(_ == "GIACENZA"), List(List(X.S("TELO"))))
    readSheet(withoutStock).left.map(_.toChain.toList.map(_.message)) shouldEqual
      Left(List(s"Riga 1: mancano le intestazioni GIACENZA (servono ${headers.mkString(", ")})"))
    MaterialImport.readSheet(withoutStock).map(_.map(_.stock)) shouldEqual Right(List(None))
    rowsOf(workbook(headers, teloRows(X.N(10), X.N(40)))).map(_.stock) shouldEqual List(
      Some(MaterialImport.CellValue.Number(40)),
      Some(MaterialImport.CellValue.Number(40)),
    )

  "plan" should "leave a material identical to the stored one unchanged, writing nothing" in:
    val plan = planned(
      teloRows(X.N(10), X.N(40)) ++ List(mpnRow("vite", "pz", "Materiale VITE", "", X.N(0.25), "", X.N(40), "fornitore  chiuso", "v-1", "", X.N(0.1))),
    )
    plan.updates shouldEqual Nil
    plan.unchanged shouldEqual List("TELO", "VITE")
    MaterialBulkUpdateResponse.of(plan, dryRun = true) shouldEqual MaterialBulkUpdateResponse(true, 0, 0, 2, Nil, Nil, Nil, Nil)

  it should "replace the customer price, describing the change with 4 decimals" in:
    val plan = planned(teloRows(X.N(10.5), X.N(40)))
    val planned1 = update(plan, "TELO")
    planned1.after shouldEqual telo.info.copy(customerPrice = UnitPrice.applyUnsafe(105000L))
    planned1.adjustment shouldEqual None
    planned1.infoChanged shouldEqual true
    planned1.changes shouldEqual List("Prezzo cliente 10,0000 € → 10,5000 €")
    MaterialBulkUpdateResponse.of(plan, dryRun = true) shouldEqual
      MaterialBulkUpdateResponse(
        true,
        1,
        0,
        0,
        Nil,
        Nil,
        Nil,
        List(MaterialChangeDto("TELO", "Materiale TELO", List("Prezzo cliente 10,0000 € → 10,5000 €"))),
      )

  it should "adjust the stock up or down to GIACENZA, and leave it alone when GIACENZA is blank" in:
    val down = update(planned(teloRows(X.N(10), X.N(38))), "TELO")
    down.infoChanged shouldEqual false
    down.adjustment.map(a => (a.delta.value, a.target.value)) shouldEqual Some((-2000L, 38000L))
    down.changes shouldEqual List("Giacenza 40 → 38 (−2)")
    val up = update(planned(teloRows(X.N(10), X.S("42,5"))), "TELO")
    up.adjustment.map(a => (a.delta.value, a.target.value)) shouldEqual Some((2500L, 42500L))
    up.changes shouldEqual List("Giacenza 40 → 42,5 (+2,5)")
    val blank = planned(teloRows(X.N(11), X.Blank))
    update(blank, "TELO").adjustment shouldEqual None
    MaterialBulkUpdateResponse.of(planned(teloRows(X.N(10), X.N(38))), dryRun = false).adjusted shouldEqual 1

  it should "bring a material without stock to GIACENZA" in:
    val plan = planned(List(row("NUOVO", "pz", "Materiale NUOVO", "", X.N(0.1), "", X.N(7))))
    update(plan, "NUOVO").adjustment.map(_.delta.value) shouldEqual Some(7000L)

  it should "add a new MPN and update an existing one, keeping the MPNs missing from the file" in:
    val plan = planned(
      List(
        mpnRow("TELO", "mt", "Materiale TELO", "Tessuti", X.N(10), "Per capottine", X.N(40), "nautea", "ac-152", "Acrylic 152 navy", X.N(3.6)),
        mpnRow("TELO", "mt", "Materiale TELO", "Tessuti", X.N(10), "Per capottine", X.N(40), "Boat  Rigging", "AC-170", "Nuovo", X.N(4)),
      ),
    )
    val planned1 = update(plan, "TELO")
    planned1.after.mpns shouldEqual List(
      mpn("AC-152", nautea, Some("Acrylic 152 navy"), Some(36000L)),
      mpn("AC-160", rigging, None, None),
      mpn("AC-170", rigging, Some("Nuovo"), Some(40000L)),
    )
    planned1.changes shouldEqual List(
      "MPN AC-152 (Nautea): descrizione fornitore «Acrylic 152» → «Acrylic 152 navy»",
      "MPN AC-152 (Nautea): prezzo fornitore 3,5000 € → 3,6000 €",
      "MPN aggiunto AC-170 (Boat Rigging)",
    )

  it should "keep the MPN of a deleted supplier, and describe cleared fields" in:
    val plan = planned(
      List(
        row("TELO", "mt", "Telo acrilico", "", X.N(10), "", X.N(40)),
        mpnRow("VITE", "pz", "Materiale VITE", "Viteria", X.N(0.25), "Inox", X.N(40), "Fornitore Chiuso", "V-1", "", X.Blank),
      ),
    )
    update(plan, "TELO").after shouldEqual telo.info.copy(description = "Telo acrilico", materialType = None, notes = None)
    update(plan, "TELO").changes shouldEqual List("Descrizione «Materiale TELO» → «Telo acrilico»", "Tipologia svuotata", "Note svuotate")
    update(plan, "VITE").after.mpns shouldEqual List(mpn("V-1", gone, None, None))
    update(plan, "VITE").changes shouldEqual
      List("Tipologia impostata «Viteria»", "Note impostate «Inox»", "MPN V-1 (Fornitore Chiuso): prezzo fornitore 0,1000 € → nessuno")

  it should "list the unknown codes and leave them out" in:
    val plan = planned(teloRows(X.N(11), X.N(40)) ++ List(row("ignoto", "pz", "Ignoto", "", X.S("non un prezzo"), "", X.Blank)))
    plan.unknown shouldEqual List("IGNOTO")
    plan.updates.map(_.code) shouldEqual List("TELO")
    MaterialBulkUpdateResponse.of(plan, dryRun = true).unknown shouldEqual List("IGNOTO")

  it should "report a supplier that is not active, or ambiguous, for a new MPN" in:
    problems(List(mpnRow("NUOVO", "pz", "Materiale NUOVO", "", X.N(0.1), "", X.Blank, "Sail Service", "S-1", "", X.Blank))) shouldEqual
      List("Riga 2, FORNITORE: il fornitore Sail Service non è fra i fornitori attivi; crealo nell'anagrafica fornitori oppure correggi il nome")
    problems(List(mpnRow("NUOVO", "pz", "Materiale NUOVO", "", X.N(0.1), "", X.Blank, "Fornitore Chiuso", "C-9", "", X.Blank))) shouldEqual
      List("Riga 2, FORNITORE: il fornitore Fornitore Chiuso non è fra i fornitori attivi; crealo nell'anagrafica fornitori oppure correggi il nome")

  it should "reject an MPN another material has, or that two materials of the file add" in:
    problems(List(mpnRow("NUOVO", "pz", "Materiale NUOVO", "", X.N(0.1), "", X.Blank, "Nautea", "ac-152", "", X.Blank))) shouldEqual
      List("Riga 2, CODICE MPN: l'MPN AC-152 di Nautea è già usato dal materiale TELO")
    val plan = planOf(
      List(
        mpnRow("NUOVO", "pz", "Materiale NUOVO", "", X.N(0.1), "", X.Blank, "Nautea", "X-1", "", X.Blank),
        mpnRow("VITE", "pz", "Materiale VITE", "", X.N(0.3), "", X.Blank, "Nautea", "X-1", "", X.Blank),
      ),
    )
    plan.problems.map(_.message) shouldEqual List("Righe 2, 3: MPN X-1 di Nautea indicato per più materiali (NUOVO, VITE)")
    plan.ignored shouldEqual List("NUOVO", "VITE")

  it should "reject a unit change of a material with movements" in:
    problems(List(row("VITE", "kg", "Materiale VITE", "", X.N(0.25), "", X.Blank))) shouldEqual
      List(
        "Riga 2 (VITE): L'unità di misura del materiale VITE non può cambiare: sono già registrati movimenti di magazzino.",
      )
    update(planned(List(row("NUOVO", "kg", "Materiale NUOVO", "", X.N(0.1), "", X.Blank))), "NUOVO").changes shouldEqual
      List("Unità di misura pz → kg")

  it should "reject a fractional GIACENZA for pieces and a negative one" in:
    problems(List(row("VITE", "pz", "Materiale VITE", "", X.N(0.25), "", X.N(2.5)))) shouldEqual
      List(
        "Riga 2 (VITE): GIACENZA: Quantità: il materiale VITE è gestito a unità intere (pezzi/confezioni), la quantità deve essere un numero intero",
      )
    problems(List(row("VITE", "pz", "Materiale VITE", "", X.N(0.25), "", X.N(-1)))).map(
      _.startsWith("Riga 2 (VITE): GIACENZA: Giacenza insufficiente per il materiale VITE"),
    ) shouldEqual List(true)
    problems(List(row("VITE", "pz", "Materiale VITE", "", X.N(0.25), "", X.S("tanti")))) shouldEqual
      List("Riga 2, GIACENZA: 'tanti' non è una quantità valida (scrivi ad esempio 12,5)")

  it should "ignore the whole material when its rows disagree, and update the others" in:
    val plan = planOf(
      List(
        mpnRow("TELO", "mt", "Materiale TELO", "Tessuti", X.N(10), "Per capottine", X.N(40), "Nautea", "AC-152", "Acrylic 152", X.N(3.5)),
        mpnRow("TELO", "mt", "Materiale TELO", "Tessuti", X.N(12), "Per capottine", X.N(41), "Boat Rigging", "AC-160", "", X.Blank),
        row("NUOVO", "pz", "Materiale NUOVO", "", X.N(0.2), "", X.Blank),
      ),
    )
    plan.problems.map(_.message) shouldEqual List(
      "Righe 2, 3 (TELO): PREZZO CLIENTE diversi: 10,00 €, 12,00 €",
      "Righe 2, 3 (TELO): GIACENZA diverse: 40, 41",
    )
    plan.ignored shouldEqual List("TELO")
    plan.updates.map(_.code) shouldEqual List("NUOVO")

  it should "require the description and the code" in:
    val plan = planOf(List(row("NUOVO", "pz", "", "", X.N(0.1), "", X.Blank), row("", "pz", "Senza codice", "", X.N(0.1), "", X.Blank)))
    plan.problems shouldEqual List(
      Problem(2, "Riga 2 (NUOVO): DESCRIZIONE: il valore è obbligatorio"),
      Problem(3, "Riga 3, CODICE: il valore è obbligatorio"),
    )
    plan.ignored shouldEqual List("NUOVO")

  "template" should "write one row per MPN with the template headers, numbers, and unit aliases" in:
    val book = template(materials, context(Nil).supplierNames, today)
    book.sheets.map(_.name) shouldEqual List("Aggiornamento", "Istruzioni")
    val sheet = book.sheets.headOption.getOrElse(fail("no sheet"))
    sheet.columns.map(_.header) shouldEqual headers
    sheet.rows.map(_.take(2)) shouldEqual List(
      List(WarehouseExport.Cell.Text("NUOVO"), WarehouseExport.Cell.Text("pz")),
      List(WarehouseExport.Cell.Text("TELO"), WarehouseExport.Cell.Text("mt")),
      List(WarehouseExport.Cell.Text("TELO"), WarehouseExport.Cell.Text("mt")),
      List(WarehouseExport.Cell.Text("VITE"), WarehouseExport.Cell.Text("pz")),
    )
    sheet.rows.lift(1).map(_.drop(4)) shouldEqual Some(
      List(
        WarehouseExport.Cell.Number(BigDecimal("10.0000"), WarehouseExport.NumberFormat.UnitCost),
        WarehouseExport.Cell.Text("Per capottine"),
        WarehouseExport.Cell.Number(BigDecimal("40.000"), WarehouseExport.NumberFormat.Quantity),
        WarehouseExport.Cell.Text("Nautea"),
        WarehouseExport.Cell.Text("AC-152"),
        WarehouseExport.Cell.Text("Acrylic 152"),
        WarehouseExport.Cell.Number(BigDecimal("3.5000"), WarehouseExport.NumberFormat.UnitCost),
      ),
    )
    sheet.rows.headOption.map(_.drop(7)) shouldEqual Some(List.fill(4)(WarehouseExport.Cell.Blank))
    templateFileName(today) shouldEqual "aggiornamento-magazzino-2026-11-27.xlsx"

  it should "round-trip: the template loaded back unchanged changes nothing" in:
    val fractional = record(info(4, "CIMA", UnitOfMeasure.LinearMeters, 12345L, Nil, Some("Cime"), Some("Nota, con virgola")), 2505L)
    val all = fractional :: materials
    val bytes = WarehouseExport.write(template(all, context(Nil).supplierNames, today)).unsafeRunSync()
    val rows = rowsOf(bytes)
    val plan = MaterialBulkUpdate.plan(rows, context(rows).copy(materials = all))
    plan.problems shouldEqual Nil
    plan.updates shouldEqual Nil
    plan.unknown shouldEqual Nil
    plan.ignored shouldEqual Nil
    plan.unchanged shouldEqual List("CIMA", "NUOVO", "TELO", "VITE")

  "MaterialBulkUpdateResponse" should "travel as JSON with the field names the frontend reads" in:
    val response =
      MaterialBulkUpdateResponse(
        false,
        1,
        1,
        2,
        List("X"),
        List("Y"),
        List("Riga 3, GIACENZA: …"),
        List(MaterialChangeDto("A", "Uno", List("Giacenza 1 → 2 (+1)"))),
      )
    response.asJson.noSpaces shouldEqual
      """{"dryRun":false,"updated":1,"adjusted":1,"unchanged":2,"unknown":["X"],"ignored":["Y"],"problems":["Riga 3, GIACENZA: …"],""" +
      """"changes":[{"code":"A","description":"Uno","changes":["Giacenza 1 → 2 (+1)"]}]}"""
    decode[MaterialBulkUpdateResponse](response.asJson.noSpaces) shouldEqual Right(response)

  "MaterialHttpApi.bulkUpdate" should "take the dryRun flag and the raw xlsx bytes" in:
    val served = MaterialHttpApi.bulkUpdate
      .serverSecurityLogicSuccess[Unit, IO](_ => IO.unit)
      .serverLogic(_ => (dryRun, body) => IO.pure(Right(MaterialBulkUpdateResponse(dryRun.getOrElse(false), body.length, 0, 0, Nil, Nil, Nil, Nil))))
    val routes = Http4sServerInterpreter[IO]().toRoutes(served)
    def post(query: String): String =
      val request = Request[IO](Method.POST, Uri.unsafeFromString(s"/api/v1/warehouse/materials/bulk-update$query"))
        .withHeaders(
          Headers(Authorization(Credentials.Token(AuthScheme.Bearer, "token")), `Content-Type`(MediaType.unsafeParse(WarehouseExport.mediaType))),
        )
        .withBodyStream(fs2.Stream.emits(List[Byte](1, 2, 3)))
      routes.orNotFound.run(request).flatMap(_.as[String]).unsafeRunSync()
    decode[MaterialBulkUpdateResponse](post("?dryRun=true")) shouldEqual Right(MaterialBulkUpdateResponse(true, 3, 0, 0, Nil, Nil, Nil, Nil))
    decode[MaterialBulkUpdateResponse](post("")) shouldEqual Right(MaterialBulkUpdateResponse(false, 3, 0, 0, Nil, Nil, Nil, Nil))

  "MaterialHttpApi.updateTemplate" should "serve the workbook as an attachment, before the material read route" in:
    val template = MaterialHttpApi.updateTemplate
      .serverSecurityLogicSuccess[Unit, IO](_ => IO.unit)
      .serverLogic(_ => _ => IO.pure(Right((Array[Byte](1, 2), WarehouseReportsHttpApi.contentDisposition(templateFileName(today))))))
    val read = MaterialHttpApi.read
      .serverSecurityLogicSuccess[Unit, IO](_ => IO.unit)
      .serverLogic(_ => id => IO.pure(Left(WarehouseHttpSupport.materialNotFound(id))))
    val routes = Http4sServerInterpreter[IO]().toRoutes(List(template, read))
    val request = Request[IO](Method.GET, Uri.unsafeFromString("/api/v1/warehouse/materials/update-template.xlsx"))
      .withHeaders(Headers(Authorization(Credentials.Token(AuthScheme.Bearer, "token"))))
    val response = routes.orNotFound.run(request).unsafeRunSync()
    response.status.code shouldEqual 200
    response.headers.get(org.typelevel.ci.CIString("Content-Disposition")).map(_.head.value) shouldEqual
      Some("attachment; filename=\"aggiornamento-magazzino-2026-11-27.xlsx\"")
    response.headers.get(org.typelevel.ci.CIString("Content-Type")).map(_.head.value) shouldEqual Some(WarehouseExport.mediaType)
end MaterialBulkUpdateTest
