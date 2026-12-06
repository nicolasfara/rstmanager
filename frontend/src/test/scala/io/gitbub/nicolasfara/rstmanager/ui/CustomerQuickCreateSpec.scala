package io.gitbub.nicolasfara.rstmanager.ui

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the draft the quick customer creation of the order page starts from. */
final class CustomerQuickCreateSpec extends AnyFunSuite with Matchers:

  import CustomerQuickCreateModel.*

  test("a blank search text gives the empty form"):
    prefill("   ") shouldBe CustomerForm.empty

  test("a person's name is split into name and surname"):
    val state = prefill("  Mario  De Rossi ")
    state.customerType shouldBe CustomerForm.individual
    state.name shouldBe "Mario"
    state.surname shouldBe "De Rossi"

  test("a single word becomes the name"):
    val state = prefill("Bianchi")
    state.name shouldBe "Bianchi"
    state.surname shouldBe ""

  test("a text ending with a company suffix becomes the business name of a company"):
    val state = prefill("Cantiere Rossi S.r.l.")
    state.customerType shouldBe CustomerForm.company
    state.businessName shouldBe "Cantiere Rossi S.r.l."
    state.name shouldBe ""

  test("a lone suffix-like word is still a name"):
    prefill("Sas").customerType shouldBe CustomerForm.individual

  test("only the fields under 'Altri dati' are secondary"):
    CustomerForm.Field.values.filter(isSecondary).toSet shouldBe Set(CustomerForm.Field.PostalCode, CustomerForm.Field.FiscalCode)
end CustomerQuickCreateSpec
