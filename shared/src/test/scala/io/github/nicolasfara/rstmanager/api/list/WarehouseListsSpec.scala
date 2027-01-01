package io.github.nicolasfara.rstmanager.api.list

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.*
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Direction, SortBy }

import io.circe.parser.decode
import io.circe.syntax.*
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the paged lists of the warehouse: suppliers, materials and delivery notes. */
final class WarehouseListsSpec extends AnyFunSuite with Matchers:
  private def id(n: Int): UUID = UUID.fromString(f"00000000-0000-0000-0000-$n%012d").nn

  private val everything = ListQuery(0, 25, "", None)

  private def sortedBy(column: String, direction: Direction): ListQuery = everything.copy(sort = Some(SortBy(column, direction)))

  // ---- Suppliers ---------------------------------------------------------------------------------

  private def supplier(n: Int, name: String, email: Option[String], phone: Option[String]): SupplierResponse =
    SupplierResponse(id(n), name, None, email, phone, None, None)

  private val suppliers = List(
    supplier(3, "vele Srl", None, Some("0541 1")),
    supplier(2, "Ancore Spa", Some("info@ancore.it"), None),
    supplier(1, "Ancore Spa", None, None),
  )

  /** The last digit of the id of each supplier of the page. */
  private def supplierIds(rows: List[SupplierResponse], query: ListQuery): String =
    SupplierList.page(rows, query).items.map(_.id.toString.takeRight(1)).mkString(" ")

  test("suppliers go by name without case, and by id among equal names, whatever order they arrive in"):
    supplierIds(suppliers, everything) shouldBe "1 2 3"
    supplierIds(suppliers.reverse, everything) shouldBe "1 2 3"

  test("the contacts of a supplier sort by email or phone, and those without any go last both ways"):
    supplierIds(suppliers, sortedBy(SupplierList.Columns.contacts, Direction.Ascending)) shouldBe "3 2 1"
    supplierIds(suppliers, sortedBy(SupplierList.Columns.contacts, Direction.Descending)) shouldBe "2 3 1"

  test("a supplier search counts every match and returns one page of them"):
    val found = SupplierList.page(suppliers, ListQuery(1, 1, "ANCORE", None))
    found.items.flatMap(_.email) shouldBe List("info@ancore.it")
    found.total shouldBe 2

  // ---- Materials ---------------------------------------------------------------------------------

  private def material(n: Int, code: String, unit: String, stock: String, value: Option[String], from: String): MaterialResponse =
    MaterialResponse(
      id(n),
      code,
      s"Materiale $n",
      None,
      None,
      unit,
      "1.0000",
      List(MpnDto(s"MPN-$n", id(90 + n), None, None)),
      List(MaterialSupplierDto(id(90 + n), from, active = true)),
      "2026-01-01",
      archived = false,
      None,
      StockDto(stock, None, value, "0.000", negative = false),
    )

  private val materials = List(
    material(1, "TES-10", "pieces", "9.000", Some("100.00"), "Vele Srl"),
    material(2, "TES-9", "square_meters", "-1.000", None, "Ancore Spa"),
    material(3, "ALU-1", "packs", "10.000", Some("20.00"), "Boe Snc"),
  )

  private def codes(query: ListQuery): List[String] = MaterialList.page(materials, query).items.map(_.internalCode)

  test("materials go by code, with the numbers in it compared as numbers"):
    codes(everything) shouldBe List("ALU-1", "TES-9", "TES-10")

  test("materials sort by stock as a number, by value with the unknown ones last, by unit and by supplier"):
    codes(sortedBy(MaterialList.Columns.stock, Direction.Ascending)) shouldBe List("TES-9", "TES-10", "ALU-1")
    codes(sortedBy(MaterialList.Columns.value, Direction.Descending)) shouldBe List("TES-10", "ALU-1", "TES-9")
    codes(sortedBy(MaterialList.Columns.unit, Direction.Ascending)) shouldBe List("ALU-1", "TES-9", "TES-10")
    codes(sortedBy(MaterialList.Columns.suppliers, Direction.Ascending)) shouldBe List("TES-9", "ALU-1", "TES-10")

  test("materials are searched by supplier name and MPN too"):
    codes(everything.copy(search = "boe")) shouldBe List("ALU-1")
    codes(everything.copy(search = "mpn-2 tes")) shouldBe List("TES-9")

  // ---- Delivery notes ----------------------------------------------------------------------------

  private def note(n: Int, number: String, date: String, total: String, status: String): DeliveryNoteResponse =
    DeliveryNoteResponse(id(n), number, date, id(90), "Ancore Spa", supplierActive = true, None, status, date, None, None, None, Nil, total)

  private val notes = List(
    note(1, "10", "2026-03-01", "10.50", "registered"),
    note(2, "9", "2026-03-01", "0.25", "registered"),
    note(3, "100", "2026-04-02", "5.00", "cancelled"),
  )

  private def numbers(query: ListQuery): List[String] = DeliveryNoteList.page(notes, query).page.items.map(_.number)

  test("delivery notes go from the latest day, then by number"):
    numbers(everything) shouldBe List("100", "9", "10")

  test("the cancelled delivery notes sort after the registered ones"):
    numbers(sortedBy(DeliveryNoteList.Columns.status, Direction.Ascending)) shouldBe List("9", "10", "100")

  test("the amount covers every matching note on all the pages, without the cancelled ones"):
    val first = DeliveryNoteList.page(notes, ListQuery(0, 1, "", None))
    (first.page.items.size, first.page.total, first.inPeriod, first.amount) shouldBe (1, 3, 3, "10.75")
    val searched = DeliveryNoteList.page(notes, everything.copy(search = "10"))
    (searched.page.total, searched.inPeriod, searched.amount) shouldBe (2, 3, "10.50")
    DeliveryNoteList.page(Nil, everything).amount shouldBe "0.00"

  test("a page of delivery notes survives its JSON"):
    val page = DeliveryNoteList.page(notes, everything)
    decode[DeliveryNotePage](page.asJson.noSpaces) shouldBe Right(page)

  test("the declared column keys are the ones that sort"):
    SupplierList.columns.keySet shouldBe SupplierList.Columns.all
    MaterialList.columns.keySet shouldBe MaterialList.Columns.all
    DeliveryNoteList.columns.keySet shouldBe DeliveryNoteList.Columns.all
end WarehouseListsSpec
