package io.github.nicolasfara.rstmanager.work.domain.order

import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class OrderNumbersTest extends AnyFlatSpecLike:
  private def next(year: Int, existing: String*): String = OrderNumbers.next(year, existing)

  "OrderNumbers.next" should "start the sequence of a year from 001" in:
    next(2026) shouldEqual "ORD-2026-001"
    next(2027, "ORD-2026-014") shouldEqual "ORD-2027-001"

  it should "follow the highest number of the year, whatever the order of the existing ones" in:
    next(2026, "ORD-2026-003", "ORD-2026-011", "ORD-2026-002") shouldEqual "ORD-2026-012"

  it should "ignore numbers of other formats, typed by hand before the numbers were assigned" in:
    next(2026, "MIO-1", "ORD-2026-abc", "ORD-2026-", "ORD-2026-000", "ord-2026-050", "ORD-2026-004") shouldEqual "ORD-2026-005"

  it should "grow past three digits" in:
    next(2026, "ORD-2026-999") shouldEqual "ORD-2026-1000"
end OrderNumbersTest
