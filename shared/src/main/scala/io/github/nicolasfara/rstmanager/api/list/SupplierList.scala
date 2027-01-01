package io.github.nicolasfara.rstmanager.api.list

import io.github.nicolasfara.rstmanager.api.Dtos.SupplierResponse
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Column, Direction, SortBy }

/** The paged list of the active suppliers: its sortable columns and its search fields. */
object SupplierList:

  /** The keys of the sortable columns. */
  object Columns:
    val supplier: String = "supplier"
    val contacts: String = "contacts"
    val address: String = "address"

    val all: Set[String] = Set(supplier, contacts, address)

  private val byName: Option[SortBy] = Some(SortBy(Columns.supplier, Direction.Ascending))

  /** The sortable columns; the contacts sort by the email or, without one, by the phone. */
  val columns: Map[String, Column[SupplierResponse]] =
    Map(
      Columns.supplier -> Column.text(_.name),
      Columns.contacts -> Column.optionalText(s => s.email.orElse(s.phone)),
      Columns.address -> Column.optionalText(_.address),
    )

  /** The page of `suppliers` that `query` asks for. Unsorted, and among the ties of a sort, they go by name (then by id: names may repeat). */
  def page(suppliers: List[SupplierResponse], query: ListQuery): Page[SupplierResponse] =
    query.run(Sorting.sort(suppliers.sortBy(_.id.toString), byName, columns), ListSearch.supplier, columns)
end SupplierList
