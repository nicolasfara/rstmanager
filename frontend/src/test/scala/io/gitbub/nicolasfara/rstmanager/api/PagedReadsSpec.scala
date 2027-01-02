package io.gitbub.nicolasfara.rstmanager.api

import scala.concurrent.Future

import io.github.nicolasfara.rstmanager.api.Dtos.ApiError
import io.github.nicolasfara.rstmanager.api.list.{ ListQuery, Page }

import org.scalatest.funsuite.AsyncFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the reads that follow every page of a collection. */
final class PagedReadsSpec extends AsyncFunSuite with Matchers:
  private val pageSize = ListQuery.maxLimit

  /** Reads `lists`, one per request (the last one answers every further request); gives the result, the offsets asked and the retries. */
  private def reading(lists: List[Int]*): Future[(ApiClient.Result[List[Int]], List[Int], Int)] =
    var asked = List.empty[Int]
    var retries = 0
    PagedReads
      .all(
        { query =>
          val rows = lists(asked.size.min(lists.size - 1))
          asked = asked :+ query.offset
          Future.successful(Right(Page.of(rows, query.offset, query.limit)))
        },
        () => retries += 1,
      )(identity)
      .map((_, asked, retries))

  test("every page is read, in order, and a list that fits in one page takes one request"):
    val rows = (1 to pageSize * 2 + 1).toList
    for
      long <- reading(rows)
      short <- reading(rows.take(pageSize))
    yield
      long shouldBe (Right(rows), List(0, pageSize, pageSize * 2), 0)
      short shouldBe (Right(rows.take(pageSize)), List(0), 0)

  test("an empty list takes one request"):
    reading(Nil).map(_ shouldBe (Right(Nil), List(0), 0))

  test("a row removed between two pages restarts the read: the removed row goes, the last one is not missed"):
    val rows = (1 to pageSize + 1).toList
    reading(rows, rows.drop(1)).map(_ shouldBe (Right(rows.drop(1)), List(0, pageSize, 0), 1))

  test("a row added between two pages restarts the read: no row is repeated"):
    val rows = (1 to pageSize + 1).toList
    reading(rows, 0 :: rows).map(_ shouldBe (Right(0 :: rows), List(0, pageSize, 0, pageSize), 1))

  test("a repeated row restarts the read even if the total did not change"):
    val rows = (1 to pageSize + 1).toList
    val shifted = 0 :: rows.take(pageSize)
    reading(rows, shifted).map(_ shouldBe (Right(shifted), List(0, pageSize, 0, pageSize), 1))

  test("a list that never stops changing ends in an error, not in a partial list"):
    val growing = (1 to PagedReads.maxAttempts * 2).toList.map(extra => (1 to pageSize + extra).toList)
    reading(growing*).map { (result, _, retries) =>
      result.left.map(_.code) shouldBe Left("list-changing")
      retries shouldBe PagedReads.maxAttempts - 1
    }

  test("the failure of any page fails the read"):
    val error = ApiError("network-error", "Errore di rete", Nil)
    PagedReads
      .all(
        query => Future.successful(if query.offset == 0 then Right(Page.of((1 to pageSize + 1).toList, 0, query.limit)) else Left(error)),
        () => (),
      )(identity)
      .map(_.left.map(_.code) shouldBe Left("network-error"))
end PagedReadsSpec
