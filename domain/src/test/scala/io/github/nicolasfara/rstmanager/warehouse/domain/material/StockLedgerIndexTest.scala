package io.github.nicolasfara.rstmanager.warehouse.domain.material

import java.time.LocalDate

import io.github.nicolasfara.rstmanager.warehouse.domain.{
  Amount,
  BusinessCalendar,
  FlowGranularity,
  ReportedMaterial,
  SignedQuantity,
  UnitOfMeasure,
  UnitPrice,
  Valuation,
  WarehouseReports,
}
import io.github.nicolasfara.rstmanager.warehouse.domain.material.StockFixtures.*

import cats.syntax.all.*
import io.github.iltotore.iron.cats.given
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

/**
 * The indexed valuation of a [[StockLedger]] (the highest cost of a day looked up instead of scanned for every movement) and the bucketed flow report
 * agree with the straightforward scans they replace.
 */
class StockLedgerIndexTest extends AnyFlatSpecLike, ScalaCheckPropertyChecks:
  import BusinessCalendar.given

  given PropertyCheckConfiguration = PropertyCheckConfiguration(minSuccessful = 200)

  private def naiveMaxCostAt(ledger: StockLedger, day: LocalDate): Option[UnitPrice] =
    ledger.movements.filterNot(_.voided).filterNot(_.on.isAfter(day)).flatMap(_.pricePoint).maximumOption

  private def naiveValueOf(ledger: StockLedger, movement: StockMovement): Option[Amount] =
    if movement.valuedAtRecordedCost then movement.recordedValue
    else naiveMaxCostAt(ledger, movement.on).map(Valuation.signedAmount(movement.delta, _))

  private def naiveLines(ledger: StockLedger): List[LedgerLine] =
    ledger.movements
      .sortBy(movement => (movement.on, movement.sequence))
      .toList
      .foldLeft((0L, List.empty[LedgerLine])) { case ((balance, acc), movement) =>
        val after = if movement.voided then balance else balance + movement.delta.value
        (after, LedgerLine(movement, SignedQuantity.saturating(after), naiveValueOf(ledger, movement)) :: acc)
      }
      ._2
      .reverse

  "StockLedger.maxCostAt" should "give the highest cost recorded on or before a day, as a scan of every movement does" in:
    forAll(genLedger(40, voids = true), Gen.chooseNum(-5, 45)): (ledger, offset) =>
      ledger.maxCostAt(day(offset)) shouldEqual naiveMaxCostAt(ledger, day(offset))

  "StockLedger.lines" should "list every movement with its balance and value, as the movement-by-movement scan does" in:
    forAll(genLedger(40, voids = true)): ledger =>
      ledger.lines shouldEqual naiveLines(ledger)
      ledger.movements.foreach(movement => ledger.valueOf(movement) shouldEqual naiveValueOf(ledger, movement))

  "WarehouseReports.flows" should "total each bucket as a report restricted to that bucket's days does" in:
    val materials = Gen.zip(genLedger(70, voids = true), genLedger(70, voids = false)).map { (first, second) =>
      List(
        ReportedMaterial(MaterialRecord.created(materialInfo(materialId(1), "TES-1", UnitOfMeasure.LinearMeters), base).copy(ledger = first), None),
        ReportedMaterial(MaterialRecord.created(materialInfo(materialId(2), "VIT-1", UnitOfMeasure.Pieces), base).copy(ledger = second), None),
      )
    }
    forAll(materials, Gen.chooseNum(0, 30), Gen.chooseNum(0, 60), Gen.oneOf(FlowGranularity.values.toList)): (reported, from, length, granularity) =>
      val report = WarehouseReports.flows(reported, day(from), day(from + length), granularity)
      report.buckets.foreach { bucket =>
        bucket.totals shouldEqual WarehouseReports.flows(reported, bucket.from, bucket.to, granularity).totals
      }
end StockLedgerIndexTest
