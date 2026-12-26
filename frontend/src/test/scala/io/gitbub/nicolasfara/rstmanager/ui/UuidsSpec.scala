package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.gitbub.nicolasfara.rstmanager.Equality.given
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for reading the ids typed or picked in the forms. */
final class UuidsSpec extends AnyFunSuite with Matchers:

  private val text = "00000000-0000-0000-0000-000000000042"

  test("an id is read with its surrounding blanks ignored"):
    Uuids.parse(text) shouldBe Some(UUID.fromString(text).nn)
    Uuids.parse(s"  $text ") shouldBe Some(UUID.fromString(text).nn)

  test("a blank or malformed value is no id"):
    Uuids.parse("") shouldBe None
    Uuids.parse("   ") shouldBe None
    Uuids.parse("not-an-id") shouldBe None
end UuidsSpec
