package io.github.nicolasfara.rstmanager.api.list

import io.circe.parser.decode
import io.circe.syntax.*
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the pages of a list. */
final class PageSpec extends AnyFunSuite with Matchers:
  private val rows = (1 to 7).toList

  test("a page holds the rows from its offset and the total of the list"):
    Page.of(rows, 3, 3) shouldBe Page(List(4, 5, 6), 7, 3, 3)
    Page.of(rows, 6, 3) shouldBe Page(List(7), 7, 6, 3)

  test("an offset past the end gives the last page, also when the last page is full"):
    Page.of(rows, 99, 3) shouldBe Page(List(7), 7, 6, 3)
    Page.of(rows.take(6), 6, 3) shouldBe Page(List(4, 5, 6), 6, 3, 3)

  test("an offset inside a page gives the whole page, a negative one the first"):
    Page.of(rows, 4, 3).offset shouldBe 3
    Page.of(rows, -5, 3).offset shouldBe 0

  test("an empty list is one empty page"):
    Page.of(List.empty[Int], 50, 25) shouldBe Page(List.empty[Int], 0, 0, 25)

  test("the JSON reads back"):
    val page = Page.of(rows, 3, 3)
    decode[Page[Int]](page.asJson.noSpaces) shouldBe Right(page)
end PageSpec
