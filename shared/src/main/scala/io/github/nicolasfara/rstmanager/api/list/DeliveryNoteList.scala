package io.github.nicolasfara.rstmanager.api.list

import scala.math.BigDecimal.RoundingMode
import scala.util.Try

import io.github.nicolasfara.rstmanager.api.Dtos.DeliveryNoteResponse
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Column, Direction, SortBy }

import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

/**
 * One page of the delivery notes: a [[Page]] with the figures a page alone cannot give, how many notes the period and supplier filters keep before
 * the search (`inPeriod`) and the total `amount` (2 decimals) of every note that matches, on all the pages, cancelled ones excluded.
 */
final case class DeliveryNotePage(items: List[DeliveryNoteResponse], total: Int, offset: Int, limit: Int, inPeriod: Int, amount: String)
    derives CanEqual:
  def page: Page[DeliveryNoteResponse] = Page(items, total, offset, limit)

object DeliveryNotePage:
  given Codec[DeliveryNotePage] = deriveCodec

/** The paged list of the delivery notes ("DDT"): its filters, its sortable columns and its search fields. */
object DeliveryNoteList:

  /** The query parameters of the filters: first and last day (inclusive), supplier. */
  val fromParam: String = "from"
  val toParam: String = "to"
  val supplierParam: String = "supplierId"

  /** The keys of the sortable columns. */
  object Columns:
    val date: String = "date"
    val number: String = "number"
    val supplier: String = "supplier"
    val lines: String = "lines"
    val total: String = "total"
    val status: String = "status"

    val all: Set[String] = Set(date, number, supplier, lines, total, status)

  /** True for a delivery note that was cancelled: it no longer loads any stock and cannot be changed. */
  def isCancelled(note: DeliveryNoteResponse): Boolean = note.status == "cancelled"

  /** The sortable columns; the cancelled notes go after the registered ones. */
  val columns: Map[String, Column[DeliveryNoteResponse]] =
    Map(
      Columns.date -> Column.text(_.date),
      Columns.number -> Column.text(_.number),
      Columns.supplier -> Column.text(_.supplierName),
      Columns.lines -> Column.by(_.lines.size),
      Columns.total -> Column.decimal(_.total),
      Columns.status -> Column.by(isCancelled),
    )

  /** The total of the `notes` that are not cancelled (2 decimals). */
  def amount(notes: List[DeliveryNoteResponse]): String =
    val total = notes.filterNot(isCancelled).flatMap(note => Try(BigDecimal(note.total)).toOption).sum
    total.setScale(2, RoundingMode.HALF_UP).bigDecimal.toPlainString.nn

  /**
   * The page that `query` asks for of `notes`, already filtered by period and supplier. Unsorted, and among the ties of a sort, the latest day comes
   * first, then the number (then the id: two suppliers may use the same number).
   */
  def page(notes: List[DeliveryNoteResponse], query: ListQuery): DeliveryNotePage =
    val byNumber = Sorting.sort(notes.sortBy(_.id.toString), Some(SortBy(Columns.number, Direction.Ascending)), columns)
    val latestFirst = Sorting.sort(byNumber, Some(SortBy(Columns.date, Direction.Descending)), columns)
    val matches = SearchTerms.matcher(query.search)
    val found = query.run(latestFirst, ListSearch.deliveryNote, columns)
    DeliveryNotePage(
      found.items,
      found.total,
      found.offset,
      found.limit,
      notes.size,
      amount(notes.filter(note => matches(ListSearch.deliveryNote(note)))),
    )
end DeliveryNoteList
