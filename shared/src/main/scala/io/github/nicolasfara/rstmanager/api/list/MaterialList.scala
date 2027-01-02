package io.github.nicolasfara.rstmanager.api.list

import io.github.nicolasfara.rstmanager.api.Dtos.MaterialResponse
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Column, Direction, SortBy }

/** The paged list of the warehouse materials: its sortable columns and its search fields. */
object MaterialList:

  /** The query parameter that lists the archived materials too. */
  val includeArchivedParam: String = "includeArchived"

  /** The keys of the sortable columns. */
  object Columns:
    val code: String = "code"
    val description: String = "description"
    val materialType: String = "type"
    val unit: String = "unit"
    val stock: String = "stock"
    val value: String = "value"
    val price: String = "price"
    val suppliers: String = "suppliers"

    val all: Set[String] = Set(code, description, materialType, unit, stock, value, price, suppliers)

  /** The wire names of the units of measure, in the alphabetical order of the labels the SPA shows for them (cf, kg, m, m², pz). */
  val units: List[String] = List("packs", "kilograms", "linear_meters", "square_meters", "pieces")

  private val unitRank: Map[String, Int] = units.zipWithIndex.toMap

  private val byCode: Option[SortBy] = Some(SortBy(Columns.code, Direction.Ascending))

  /** The sortable columns; the suppliers sort by the first one. */
  val columns: Map[String, Column[MaterialResponse]] =
    Map(
      Columns.code -> Column.text(_.internalCode),
      Columns.description -> Column.text(_.description),
      Columns.materialType -> Column.optionalText(_.materialType),
      Columns.unit -> Column.by(m => unitRank.getOrElse(m.unit, unitRank.size)),
      Columns.stock -> Column.decimal(_.stock.quantity),
      Columns.value -> Column.optionalDecimal(_.stock.value),
      Columns.price -> Column.decimal(_.customerPrice),
      Columns.suppliers -> Column.optionalText(_.suppliers.headOption.map(_.name)),
    )

  /**
   * The page of `materials` that `query` asks for. Unsorted, and among the ties of a sort, they go by code (then by id: an archived material frees
   * its code, so codes may repeat).
   */
  def page(materials: List[MaterialResponse], query: ListQuery): Page[MaterialResponse] =
    query.run(Sorting.sort(materials.sortBy(_.id.toString), byCode, columns), ListSearch.material, columns)
end MaterialList
