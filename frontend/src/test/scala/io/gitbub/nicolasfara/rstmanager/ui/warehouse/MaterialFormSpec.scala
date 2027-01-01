package io.gitbub.nicolasfara.rstmanager.ui.warehouse

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.*

import io.gitbub.nicolasfara.rstmanager.Equality.given
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import MaterialForm.*

/** Unit tests for the pure material form: request building, validation messages, and the MPN rows editor. */
final class MaterialFormSpec extends AnyFunSuite with Matchers:

  // strictEquality: `shouldBe` compares these DTOs structurally, so it needs CanEqual instances.
  private given CanEqual[MpnDto, MpnDto] = CanEqual.derived
  private given CanEqual[MaterialRequest, MaterialRequest] = CanEqual.derived

  private def uuid(s: String): UUID = UUID.fromString(s).nn

  private val supplierA = uuid("00000000-0000-0000-0000-0000000000a1")
  private val supplierB = uuid("00000000-0000-0000-0000-0000000000b2")
  private val materialId = uuid("00000000-0000-0000-0000-0000000000f1")

  // Base fixture; tests derive their variant via `.copy` (project style forbids method default args).
  private val valid: State =
    MaterialForm.empty.copy(internalCode = " tes-001 ", description = " Tessuto blu ", unit = "linear_meters", customerPrice = "18,5")

  private def row(key: Int, supplier: String, code: String): MpnRow = MpnRow(key, supplier, code, "", "")

  // ---- request building --------------------------------------------------------------------------

  test("request trims the text, converts the Italian price, and drops blank optional values"):
    val request = valid.copy(materialType = "  ", notes = " per capottine ").request
    request shouldBe Some(MaterialRequest("tes-001", "Tessuto blu", None, Some("per capottine"), "linear_meters", "18.5000", Nil))

  test("request maps filled MPN rows and ignores rows left completely blank"):
    val state =
      valid.copy(mpns =
        List(MpnRow(0, supplierA.toString, " ac-152 ", " Acrylic ", ""), MpnRow(1, "", " ", "", " "), MpnRow(2, supplierB.toString, "X9", "", "")),
      )
    state.errors shouldBe Nil
    state.request.map(_.mpns) shouldBe Some(List(MpnDto("ac-152", supplierA, Some("Acrylic")), MpnDto("X9", supplierB, None)))

  test("request maps the expected purchase price of an MPN row, blank as absent"):
    val state = valid.copy(mpns = List(MpnRow(0, supplierA.toString, "A1", "", " 3,5 "), MpnRow(1, supplierB.toString, "B1", "", "")))
    state.errors shouldBe Nil
    state.request.map(_.mpns) shouldBe Some(List(MpnDto("A1", supplierA, None, Some("3.5000")), MpnDto("B1", supplierB, None, None)))

  test("an unreadable expected purchase price is reported with the MPN row position"):
    val state = valid.copy(mpns = List(row(0, supplierA.toString, "A1"), MpnRow(1, supplierB.toString, "B1", "", "1,23456")))
    state.errors shouldBe List("Prezzo acquisto previsto non valido nella riga MPN 2 (es. 3,50, al massimo 4 decimali)")
    state.request shouldBe None

  test("a row with only an expected price is not blank"):
    MpnRow(0, "", "", "", "2").isBlank shouldBe false
    valid.copy(mpns = List(MpnRow(0, "", "", "", "2"))).errors shouldBe List(
      "Fornitore mancante nella riga MPN 1",
      "Codice mancante nella riga MPN 1",
    )

  test("request is None while the form has errors"):
    valid.copy(internalCode = "").request shouldBe None
    valid.copy(customerPrice = "abc").request shouldBe None

  // ---- validation --------------------------------------------------------------------------------

  test("the empty form reports every required field"):
    MaterialForm.empty.errors shouldBe List("Codice obbligatorio", "Descrizione obbligatoria", "Prezzo cliente obbligatorio")

  test("a valid form has no errors"):
    valid.errors shouldBe Nil

  test("an unparseable or over-precise price is reported as invalid"):
    for price <- List("abc", "1,23456", "-3", "1,2,3") do
      withClue(price)(valid.copy(customerPrice = price).errors shouldBe List("Prezzo non valido (es. 18,50, al massimo 4 decimali)"))
    valid.copy(customerPrice = "1.234,5678").errors shouldBe Nil

  test("an unknown unit is reported"):
    valid.copy(unit = "barrels").errors shouldBe List("Unità di misura non valida")

  test("MPN rows report a missing supplier or code with their 1-based position"):
    val state = valid.copy(mpns = List(row(0, supplierA.toString, "A1"), row(1, "", "B1"), row(2, supplierB.toString, " "), row(3, "garbage", "C")))
    // Row 3 has a supplier but only blanks as code: reported as a missing code, not dropped as blank; "garbage" is not a supplier id.
    state.errors shouldBe List("Fornitore mancante nella riga MPN 2", "Codice mancante nella riga MPN 3", "Fornitore mancante nella riga MPN 4")

  test("the same code of the same supplier twice is reported, comparing codes as the server stores them"):
    val state = valid.copy(mpns =
      List(
        row(0, supplierA.toString, "ac-1"),
        row(1, supplierB.toString, "AC-1"),
        row(2, supplierA.toString, " AC-1 "),
        row(3, supplierA.toString, "Z"),
      ),
    )
    state.errors shouldBe List("MPN ripetuto per lo stesso fornitore nelle righe 1, 3")
    state.request shouldBe None

  test("the same code of different suppliers is allowed"):
    valid.copy(mpns = List(row(0, supplierA.toString, "AC-1"), row(1, supplierB.toString, "AC-1"))).errors shouldBe Nil

  // ---- field targeting ---------------------------------------------------------------------------

  test("field issues target their field, in display order"):
    MaterialForm.empty.copy(unit = "barrels", customerPrice = "x").issues.map(_.field) shouldBe
      List(Field.InternalCode, Field.Description, Field.Unit, Field.CustomerPrice)

  test("MPN row issues target the input of the row by key, with the position in the message but not inline"):
    val state = valid.copy(mpns = List(MpnRow(4, "", "A1", "", "1,23456"), row(9, supplierA.toString, " ")))
    state.issues.map(_.field) shouldBe List(
      Field.Mpn(4, MpnField.Supplier),
      Field.Mpn(4, MpnField.ExpectedCost),
      Field.Mpn(9, MpnField.Code),
    )
    state.errors shouldBe state.issues.map(_.message)
    state.inlineError(Field.Mpn(4, MpnField.Supplier)) shouldBe Some("Fornitore mancante")
    state.inlineError(Field.Mpn(9, MpnField.Code)) shouldBe Some("Codice mancante")
    state.inlineError(Field.Mpn(9, MpnField.Supplier)) shouldBe None

  test("a repeated MPN is reported once, on the code of its first repetition"):
    val state = valid.copy(mpns = List(row(2, supplierA.toString, "ac-1"), row(5, supplierB.toString, "AC-1"), row(7, supplierA.toString, "AC-1")))
    state.issues.map(_.field) shouldBe List(Field.Mpn(7, MpnField.Code))
    state.inlineError(Field.Mpn(7, MpnField.Code)) shouldBe Some("MPN ripetuto per lo stesso fornitore (righe 1, 3)")

  test("checked validates once: the same issues, and the inline error of every field"):
    val state = valid.copy(
      customerPrice = "x",
      mpns = List(MpnRow(4, "", "A1", "", "1,23456"), row(2, supplierA.toString, "ac-1"), row(7, supplierA.toString, "AC-1")),
    )
    val checked = state.checked
    checked.issues shouldBe state.issues
    val fields = state.issues.map(_.field) ++ List(Field.InternalCode, Field.Mpn(2, MpnField.Code), Field.Mpn(9, MpnField.Code))
    fields.foreach(field => checked.inline.get(field) shouldBe state.inlineError(field))
    checked.inline.get(Field.CustomerPrice) shouldBe Some("Prezzo non valido (es. 18,50, al massimo 4 decimali)")
    valid.checked.issues shouldBe Nil
    valid.checked.inline shouldBe empty

  test("field ids are stable per row key"):
    MaterialForm.fieldId(Field.InternalCode) shouldBe "material-code"
    MaterialForm.fieldId(Field.Mpn(3, MpnField.ExpectedCost)) shouldBe "material-mpn-3-cost"

  test("pristine is true only for a fresh, untouched create form"):
    MaterialForm.empty.pristine shouldBe true
    MaterialForm.empty.copy(unit = "kilograms", materialType = "Tessuti").pristine shouldBe true
    MaterialForm.empty.copy(description = "x").pristine shouldBe false
    MaterialForm.empty.addRow.pristine shouldBe false
    MaterialForm.empty.copy(editingId = Some(materialId)).pristine shouldBe false

  // ---- rows editor -------------------------------------------------------------------------------

  test("addRow mints stable, increasing keys; removeRow and updateRow target a key"):
    val three = MaterialForm.empty.addRow.addRow.addRow
    three.mpns.map(_.key) shouldBe List(0, 1, 2)
    val edited = three.removeRow(1).updateRow(2)(_.copy(code = "N"))
    edited.mpns.map(r => r.key -> r.code) shouldBe List(0 -> "", 2 -> "N")
    edited.addRow.mpns.map(_.key) shouldBe List(0, 2, 3)

  // ---- fromResponse ------------------------------------------------------------------------------

  private val response: MaterialResponse =
    MaterialResponse(
      materialId,
      "TES-001",
      "Tessuto blu",
      Some("Tessuti"),
      None,
      "linear_meters",
      "1234.5000",
      List(MpnDto("AC-152", supplierA, Some("Acrylic"), Some("3.5000")), MpnDto("X9", supplierB, None)),
      List(MaterialSupplierDto(supplierA, "A", true), MaterialSupplierDto(supplierB, "B", false)),
      "2026-10-01",
      false,
      None,
      StockDto("0.000", None, None, "0.00", false),
    )

  test("fromResponse prefills the form with an Italian price and keyed MPN rows"):
    val state = MaterialForm.fromResponse(response)
    state.editingId shouldBe Some(materialId)
    state.customerPrice shouldBe "1234,50"
    state.materialType shouldBe "Tessuti"
    state.notes shouldBe ""
    state.mpns shouldBe List(MpnRow(0, supplierA.toString, "AC-152", "Acrylic", "3,50"), MpnRow(1, supplierB.toString, "X9", "", ""))
    state.addRow.mpns.map(_.key) shouldBe List(0, 1, 2)

  test("fromResponse -> request round-trips the stored material"):
    MaterialForm.fromResponse(response).request shouldBe Some(
      MaterialRequest("TES-001", "Tessuto blu", Some("Tessuti"), None, "linear_meters", "1234.5000", response.mpns),
    )

  // ---- material type suggestions ------------------------------------------------------------------

  test("materialTypes lists distinct non-blank types, case-insensitively, sorted"):
    val materials =
      List(Some("Tessuti"), Some("ferramenta"), None, Some(" tessuti "), Some(" "), Some("Accessori")).map(t => response.copy(materialType = t))
    MaterialForm.materialTypes(materials) shouldBe List("Accessori", "ferramenta", "Tessuti")
end MaterialFormSpec
