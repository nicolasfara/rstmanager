package io.github.nicolasfara.rstmanager.api.list

import io.github.nicolasfara.rstmanager.api.Dtos.CustomerResponse
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Column, Direction, SortBy }

/** The paged list of the customers: its sortable columns and its search fields. */
object CustomerList:

  /** The keys of the sortable columns. */
  object Columns:
    val customer: String = "customer"
    val contacts: String = "contacts"
    val boat: String = "boat"
    val customerType: String = "type"

    val all: Set[String] = Set(customer, contacts, boat, customerType)

  private val byName: Option[SortBy] = Some(SortBy(Columns.customer, Direction.Ascending))

  /** The name a customer is listed and searched by: the business name when there is one, else "Nome Cognome". */
  def customerName(c: CustomerResponse): String = c.businessName.getOrElse(s"${c.name} ${c.surname}")

  /** The sortable columns; the contacts sort by the email or the phone, the boat by its name or its model, the companies come before the others. */
  val columns: Map[String, Column[CustomerResponse]] =
    Map(
      Columns.customer -> Column.text(customerName),
      Columns.contacts -> Column.optionalText(c => c.email.orElse(c.phone)),
      Columns.boat -> Column.optionalText(c => c.boatName.orElse(c.boatModel)),
      Columns.customerType -> Column.text(_.customerType),
    )

  /** The page of `customers` that `query` asks for. Unsorted, and among the ties of a sort, they go by name (then by id: names may repeat). */
  def page(customers: List[CustomerResponse], query: ListQuery): Page[CustomerResponse] =
    query.run(Sorting.sort(customers.sortBy(_.id.toString), byName, columns), ListSearch.customer, columns)
end CustomerList
