package io.github.nicolasfara.rstmanager.api.list

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.*
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Direction, SortBy }

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the paged lists of the registries and the catalogs: customers, employees, tasks and manufacturings. */
final class RegistryListsSpec extends AnyFunSuite with Matchers:
  private def id(n: Int): UUID = UUID.fromString(f"00000000-0000-0000-0000-$n%012d").nn

  private val everything = ListQuery(0, 25, "", None)

  private def sortedBy(column: String, direction: Direction): ListQuery = everything.copy(sort = Some(SortBy(column, direction)))

  // ---- Employees and tasks -----------------------------------------------------------------------

  private val contract = EmployeeContractDto("full_time", "2026-01-01", None, None)

  private def employee(n: Int, name: String, surname: String): EmployeeResponse = EmployeeResponse(id(n), name, surname, contract, 40, Nil)

  private val employees = List(employee(1, "Mario", "Rossi"), employee(2, "anna", "Verdi"), employee(3, "Luca", "Bianchi"))

  test("employees go by name without case, and are searched by name and surname"):
    EmployeeList.page(employees, everything).items.map(_.name) shouldBe List("anna", "Luca", "Mario")
    EmployeeList.page(employees, everything.copy(search = "ross mar")).items.map(_.surname) shouldBe List("Rossi")

  private val tasks = List(
    TaskResponse(id(11), "Taglio", Some("Telo"), 60, Some(id(1))),
    TaskResponse(id(12), "Cucitura", None, 120, Some(id(2))),
    TaskResponse(id(13), "Montaggio", None, 30, None),
  )
  private val names = employees.map(e => e.id -> EmployeeList.employeeName(e)).toMap

  private def taskNames(query: ListQuery): List[String] = TaskList.page(tasks, query, names).items.map(_.name)

  test("tasks go by name, and sort by duration and by default employee, those without one last"):
    taskNames(everything) shouldBe List("Cucitura", "Montaggio", "Taglio")
    taskNames(sortedBy(TaskList.Columns.duration, Direction.Descending)) shouldBe List("Cucitura", "Taglio", "Montaggio")
    taskNames(sortedBy(TaskList.Columns.employee, Direction.Descending)) shouldBe List("Taglio", "Cucitura", "Montaggio")

  test("tasks are searched by the name of their default employee too"):
    taskNames(everything.copy(search = "verdi")) shouldBe List("Cucitura")

  // ---- Customers ---------------------------------------------------------------------------------

  private def customer(n: Int, surname: String, business: Option[String], customerType: String, phone: Option[String]): CustomerResponse =
    CustomerResponse(
      id(n),
      "Mario",
      surname,
      None,
      phone,
      None,
      None,
      None,
      None,
      None,
      customerType,
      business,
      None,
      None,
      None,
      None,
      None,
      None,
    )

  private val customers = List(
    customer(1, "Rossi", None, "individual", Some("0541 2")),
    customer(2, "Verdi", Some("Cantiere Azzurro"), "company", None),
    customer(3, "Bianchi", None, "individual", Some("0541 1")),
  )

  private def customerNames(query: ListQuery): List[String] = CustomerList.page(customers, query).items.map(CustomerList.customerName)

  test("customers go by the business name or the full name, companies first when sorted by type"):
    customerNames(everything) shouldBe List("Cantiere Azzurro", "Mario Bianchi", "Mario Rossi")
    customerNames(sortedBy(CustomerList.Columns.customerType, Direction.Descending)) shouldBe List("Mario Bianchi", "Mario Rossi", "Cantiere Azzurro")
    customerNames(sortedBy(CustomerList.Columns.contacts, Direction.Ascending)) shouldBe List("Mario Bianchi", "Mario Rossi", "Cantiere Azzurro")

  // ---- Manufacturings ----------------------------------------------------------------------------

  private def manufacturing(n: Int, code: String, tasks: List[TaskResponse]): ManufacturingCatalogResponse =
    ManufacturingCatalogResponse(id(n), code, s"Lavorazione $n", None, tasks.map(_.id), tasks, Nil, tasks.map(_.requiredMinutes).sum)

  private val manufacturings = List(manufacturing(21, "MFG-10", tasks.take(1)), manufacturing(22, "MFG-9", tasks))

  test("manufacturings go by code, with the numbers compared as numbers, and are searched by their tasks"):
    ManufacturingList.page(manufacturings, everything).items.map(_.code) shouldBe List("MFG-9", "MFG-10")
    ManufacturingList.page(manufacturings, sortedBy(ManufacturingList.Columns.tasks, Direction.Ascending)).items.map(_.code) shouldBe
      List("MFG-10", "MFG-9")
    ManufacturingList.page(manufacturings, everything.copy(search = "cucitura")).items.map(_.code) shouldBe List("MFG-9")

  test("the declared column keys are the ones that sort"):
    CustomerList.columns.keySet shouldBe CustomerList.Columns.all
    EmployeeList.columns.keySet shouldBe EmployeeList.Columns.all
    TaskList.columns(names).keySet shouldBe TaskList.Columns.all
    ManufacturingList.columns.keySet shouldBe ManufacturingList.Columns.all
end RegistryListsSpec
