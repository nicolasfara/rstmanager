package io.github.nicolasfara.rstmanager.api.list

/**
 * Pure column sorting of the list tables, the same on the server (the `sort` parameter of a paged list) and in the SPA: a click on a column header
 * sorts the rows by that column, ascending first, then descending, then back to the order of the server. Rows without a value in the sorted column
 * always go last, whatever the direction.
 */
object Sorting:

  enum Direction derives CanEqual:
    case Ascending, Descending

  /** The sorted `column` (its key in the table's column map) and the `direction`. */
  final case class SortBy(column: String, direction: Direction) derives CanEqual

  /**
   * How a column orders the rows, ascending or descending: the rows without a value go last in both directions, ties keep their order. Each row's
   * sort key is read once per sort (not once per comparison), so an expensive key (see [[naturalText]]) costs O(n) rather than O(n log n).
   */
  final class Column[A] private (private[list] val order: (List[A], Direction) => List[A])

  object Column:

    /** Orders the rows by `key`; the rows where it is `None` go last. */
    def optional[A, K](key: A => Option[K])(using ord: Ordering[K]): Column[A] =
      Column { (rows, direction) =>
        val keyed = rows.map(row => row -> key(row))
        val valued = keyed.collect { case (row, Some(value)) => (row, value) }
        val missing = keyed.collect { case (row, None) => row }
        val ordering = if direction == Direction.Ascending then ord else ord.reverse
        valued.sortBy(_._2)(using ordering).map(_._1) ++ missing
      }

    /** Orders the rows by `key`, which every row has. */
    def by[A, K](key: A => K)(using ord: Ordering[K]): Column[A] = optional[A, K](row => Some(key(row)))

    /** Orders the rows by the text `key` (see [[naturalText]]); blank texts go last. */
    def text[A](key: A => String): Column[A] = optionalText(row => Some(key(row)))

    /** Orders the rows by the text `key` (see [[naturalText]]); missing or blank texts go last. */
    def optionalText[A](key: A => Option[String]): Column[A] =
      optional[A, NaturalKey]((row: A) => key(row).map(_.trim.nn).filter(_.nonEmpty).map(NaturalKey.of))(using NaturalKey.ordering)

    /** Orders the rows by the decimal `key` (an API amount such as `"18.5000"`, possibly signed); unparsable amounts go last. */
    def decimal[A](key: A => String): Column[A] = optionalDecimal(row => Some(key(row)))

    /** Orders the rows by the decimal `key`; missing or unparsable amounts go last. */
    def optionalDecimal[A](key: A => Option[String]): Column[A] = optional[A, Double]((row: A) => key(row).flatMap(_.trim.nn.toDoubleOption))
  end Column

  /** A text with its [[naturalText]] chunks computed once, so sorting compares the chunks without splitting the text again. */
  private final case class NaturalKey(chunks: List[String], raw: String)

  private object NaturalKey:
    def of(text: String): NaturalKey = NaturalKey(chunks(text), text)

    val ordering: Ordering[NaturalKey] = new Ordering[NaturalKey]:
      def compare(x: NaturalKey, y: NaturalKey): Int =
        val byChunks = compareChunks(x.chunks, y.chunks)
        if byChunks != 0 then byChunks else x.raw.compareTo(y.raw)

  /**
   * Case-insensitive text order where runs of digits compare as numbers, so codes sort as people expect (`"ORD-9"` before `"ORD-10"`). ISO dates keep
   * their chronological order.
   */
  val naturalText: Ordering[String] = new Ordering[String]:
    def compare(x: String, y: String): Int = NaturalKey.ordering.compare(NaturalKey.of(x), NaturalKey.of(y))

  private val chunkPattern = "\\d+|\\D+".r

  private def chunks(text: String): List[String] = chunkPattern.findAllIn(LowerCase(text)).toList

  private def compareChunks(xs: List[String], ys: List[String]): Int = (xs, ys) match
    case (x :: xt, y :: yt) =>
      val here = if x.head.isDigit && y.head.isDigit then compareDigits(x, y) else x.compareTo(y)
      if here != 0 then here else compareChunks(xt, yt)
    case (Nil, Nil) => 0
    case (Nil, _) => -1
    case (_, Nil) => 1

  /** Compares two runs of digits by numeric value, without overflowing on long runs. */
  private def compareDigits(x: String, y: String): Int =
    val a = x.dropWhile(_ == '0')
    val b = y.dropWhile(_ == '0')
    if a.length != b.length then a.length.compareTo(b.length) else a.compareTo(b)

  /** The next sort after a click on the header of `column`: a new column starts ascending; the same one goes descending, then back to unsorted. */
  def toggle(current: Option[SortBy], column: String): Option[SortBy] = current match
    case Some(SortBy(`column`, Direction.Ascending)) => Some(SortBy(column, Direction.Descending))
    case Some(SortBy(`column`, Direction.Descending)) => None
    case _ => Some(SortBy(column, Direction.Ascending))

  /** `rows` sorted by `current` (stable: ties keep their order); unchanged when unsorted or when the column is not in `columns`. */
  def sort[A](rows: List[A], current: Option[SortBy], columns: Map[String, Column[A]]): List[A] =
    current.flatMap(sortBy => columns.get(sortBy.column).map(_.order(rows, sortBy.direction))).getOrElse(rows)
end Sorting
