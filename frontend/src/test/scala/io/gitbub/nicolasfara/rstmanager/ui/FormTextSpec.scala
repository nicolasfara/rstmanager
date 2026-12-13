package io.gitbub.nicolasfara.rstmanager.ui

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the free-text helpers of the forms. */
final class FormTextSpec extends AnyFunSuite with Matchers:

  test("optional trims the text and drops a blank one"):
    FormText.optional("  Note  ") shouldBe Some("Note")
    FormText.optional("Via Roma 1") shouldBe Some("Via Roma 1")
    FormText.optional("") shouldBe None
    FormText.optional("   ") shouldBe None
