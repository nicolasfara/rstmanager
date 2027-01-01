package io.gitbub.nicolasfara.rstmanager.api

import io.github.nicolasfara.rstmanager.api.Dtos.*

import io.circe.parser.decode
import io.circe.syntax.*
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Wire format of the bulk material update response, as sent by `POST /warehouse/materials/bulk-update`. */
final class MaterialBulkUpdateDtosSpec extends AnyFunSuite with Matchers:

  // strictEquality: `shouldBe` compares the DTO structurally, so it needs a CanEqual instance.
  private given CanEqual[MaterialBulkUpdateResponse, MaterialBulkUpdateResponse] = CanEqual.derived

  test("the bulk update response decodes the contract fields"):
    val json =
      """{"dryRun":true,"updated":1,"adjusted":1,"unchanged":3,"unknown":["NUOVO"],"ignored":["X"],"problems":["Riga 4, FORNITORE: sconosciuto"],
        |"changes":[{"code":"TES-001","description":"Tessuto","changes":["Giacenza 40 → 38 (−2)"]}]}""".stripMargin
    decode[MaterialBulkUpdateResponse](json) shouldBe
      Right(
        MaterialBulkUpdateResponse(
          true,
          1,
          1,
          3,
          List("NUOVO"),
          List("X"),
          List("Riga 4, FORNITORE: sconosciuto"),
          List(MaterialChangeDto("TES-001", "Tessuto", List("Giacenza 40 → 38 (−2)"))),
        ),
      )

  test("missing lists decode as empty"):
    decode[MaterialBulkUpdateResponse](
      """{"dryRun":false,"updated":0,"adjusted":0,"unchanged":2,"changes":[{"code":"A","description":"B"}]}""",
    ) shouldBe
      Right(MaterialBulkUpdateResponse(false, 0, 0, 2, changes = List(MaterialChangeDto("A", "B"))))

  test("the bulk update response round-trips"):
    val response = MaterialBulkUpdateResponse(false, 2, 0, 0, Nil, Nil, Nil, List(MaterialChangeDto("A", "B", List("Note svuotate"))))
    decode[MaterialBulkUpdateResponse](response.asJson.noSpaces) shouldBe Right(response)
end MaterialBulkUpdateDtosSpec
