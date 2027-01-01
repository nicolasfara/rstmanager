package io.github.nicolasfara.rstmanager.api.list

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import SearchTerms.*

/** Unit tests for the multi-term search of the searchable selects and the client-side filters. */
final class SearchTermsSpec extends AnyFunSuite with Matchers:

  test("terms splits at any run of blanks and lowers the case"):
    terms("  Tes \t BLU  navy ") shouldBe List("tes", "blu", "navy")
    terms("   ") shouldBe Nil

  test("every term must appear, in any order and case"):
    val text = "TES-001 Tessuto blu navy AC-152 X9"
    matches("navy tes", text) shouldBe true
    matches("ac-152", text) shouldBe true
    matches("x9 BLU", text) shouldBe true
    matches("blu rosso", text) shouldBe false

  test("a blank query matches everything"):
    matches("", "anything") shouldBe true
    matches("  ", "") shouldBe true

  test("matchesAny needs each term in at least one field, not all terms in the same one"):
    matchesAny("tes blu", List("TES-001", "Tessuto blu")) shouldBe true
    matchesAny("tes rosso", List("TES-001", "Tessuto blu")) shouldBe false
    matchesAny("tes", Nil) shouldBe false
  test("the compiled matchers agree with the field-by-field match, on the fields and on the joined text"):
    // The plain definition: every term in at least one lower-cased field.
    def reference(query: String, fields: List[String]): Boolean =
      val lowered = fields.map(_.toLowerCase.nn)
      terms(query).forall(term => lowered.exists(_.contains(term)))
    val queries = List("", "  ", "tes", "TES blu", "blu tes", "001 navy", "s-0", "u\nn", "rosso", "è", "ac-152 x9", "blunavy")
    val rows = List(
      Nil,
      List(""),
      List("TES-001", "Tessuto blu"),
      List("Tessuto", "blu navy", "AC-152 X9"),
      List("blu", "navy"),
      List("Caffè", "TES-0"),
    )
    for
      query <- queries
      fields <- rows
    do
      withClue(s"query «$query», fields $fields: "):
        matcher(query)(fields) shouldBe reference(query, fields)
        haystackMatcher(query)(haystack(fields)) shouldBe reference(query, fields)
        matchesAny(query, fields) shouldBe reference(query, fields)
end SearchTermsSpec
