package io.github.nicolasfara.rstmanager.service.http

import io.github.nicolasfara.rstmanager.api.list.ListQuery
import io.github.nicolasfara.rstmanager.api.list.Sorting.{ Direction, SortBy }

import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class ListParamsTest extends AnyFlatSpecLike:
  private val columns = Set("number", "status")
  private val none = ListParams(None, None, None, None, None)

  private def errors(params: ListParams): List[String] = params.toQuery(columns).fold(_.toChain.toList, query => fail(s"Accepted: $query"))

  "ListParams" should "ask for the first page, unfiltered and unsorted, by default" in:
    none.toQuery(columns).toEither shouldEqual Right(ListQuery(0, ListQuery.defaultLimit, "", None))

  it should "read every parameter" in:
    ListParams(Some(50), Some(100), Some("rossi"), Some("number"), Some(true)).toQuery(columns).toEither shouldEqual
      Right(ListQuery(50, 100, "rossi", Some(SortBy("number", Direction.Descending))))

  it should "report every invalid parameter" in:
    errors(none.copy(offset = Some(-1), limit = Some(101), sort = Some("colour"))) shouldEqual List(
      "offset: deve essere maggiore o uguale a zero",
      "limit: deve essere compreso tra 1 e 100",
      "sort: colonna 'colour' sconosciuta (ammesse: number, status)",
    )
    errors(none.copy(limit = Some(0))) shouldEqual List("limit: deve essere compreso tra 1 e 100")
end ListParamsTest
