package io.github.nicolasfara.rstmanager.work.domain.order

import io.github.iltotore.iron.*

/**
 * The order numbers the system assigns: `ORD-<year>-<sequence>`, the sequence restarting from 001 every year (padded to three digits, growing past
 * 999). Users never type them.
 */
object OrderNumbers:
  val prefix = "ORD"

  /** The sequence of `number` in `year`, when it is an assigned number of that year. */
  private def sequenceIn(year: Int, number: String): Option[Int] =
    val yearPrefix = s"$prefix-$year-"
    if number.startsWith(yearPrefix) then number.drop(yearPrefix.length).toIntOption.filter(_ > 0) else None

  /** The number following the highest one of `year` among `existing` (numbers of other years or formats are ignored). */
  def next(year: Int, existing: Iterable[String]): String :| OrderNumber =
    val sequence = existing.flatMap(sequenceIn(year, _)).foldLeft(0)(math.max) + 1
    val padded = sequence.toString.reverse.padTo(3, '0').reverse
    // Never empty: it starts with the prefix.
    s"$prefix-$year-$padded".assume[OrderNumber]
end OrderNumbers
