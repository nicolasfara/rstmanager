package io.gitbub.nicolasfara.rstmanager.api

import scala.concurrent.Future

import io.github.nicolasfara.rstmanager.api.Dtos.ApiError
import io.github.nicolasfara.rstmanager.api.list.{ ListQuery, Page }

import org.scalatest.funsuite.AsyncFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the reads that follow every page of a collection. */
final class PagedReadsSpec extends AsyncFunSuite with Matchers:
  private val pageSize = ListQuery.maxLimit

  test("every page is read, in order, and a list that fits in one page takes one request"):
    val rows = (1 to pageSize * 2 + 1).toList
    var asked = List.empty[Int]
    val read = PagedReads.all { query =>
      asked = asked :+ query.offset
      Future.successful(Right(Page.of(rows, query.offset, query.limit)))
    }
    read.map { result =>
      result shouldBe Right(rows)
      asked shouldBe List(0, pageSize, pageSize * 2)
    }

  test("an empty list takes one request"):
    PagedReads.all(query => Future.successful(Right(Page.of(List.empty[Int], query.offset, query.limit)))).map(_ shouldBe Right(Nil))

  test("a list that shrinks while it is read repeats no row"):
    val rows = (1 to pageSize + 1).toList
    PagedReads
      .all(query => Future.successful(Right(Page.of(if query.offset == 0 then rows else rows.take(pageSize), query.offset, query.limit))))
      .map(_ shouldBe Right(rows.take(pageSize)))

  test("the failure of any page fails the read"):
    val error = ApiError("network-error", "Errore di rete", Nil)
    PagedReads
      .all(query => Future.successful(if query.offset == 0 then Right(Page.of((1 to pageSize + 1).toList, 0, query.limit)) else Left(error)))
      .map(_.left.map(_.code) shouldBe Left("network-error"))
end PagedReadsSpec
