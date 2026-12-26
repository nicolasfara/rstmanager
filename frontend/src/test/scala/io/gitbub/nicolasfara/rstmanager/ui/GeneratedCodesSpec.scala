package io.gitbub.nicolasfara.rstmanager.ui

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the codes proposed by the create forms. */
final class GeneratedCodesSpec extends AnyFunSuite with Matchers:

  test("the next code follows the highest sequence of the year"):
    GeneratedCodes.next("MFG", List("MFG-2026-001", "MFG-2026-007", "MFG-2026-003"), 2026) shouldBe "MFG-2026-008"

  test("codes of other years, other prefixes or without a number do not count"):
    GeneratedCodes.next("MFG", List("MFG-2025-020", "ORD-2026-009", "MFG-2026-ABC"), 2026) shouldBe "MFG-2026-001"

  test("the sequence is padded to three digits and grows past them"):
    GeneratedCodes.next("MFG", Nil, 2026) shouldBe "MFG-2026-001"
    GeneratedCodes.next("MFG", List("MFG-2026-999"), 2026) shouldBe "MFG-2026-1000"
end GeneratedCodesSpec
