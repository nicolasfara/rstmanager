package io.gitbub.nicolasfara.rstmanager.ui

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

/** Unit tests for the order lifecycle vocabulary: labels, editability, transitions and their acknowledgements. */
final class OrderStatusSpec extends AnyFunSuite with Matchers:

  test("only in-progress and suspended orders are editable"):
    OrderStatus.isEditable("in_progress") shouldBe true
    OrderStatus.isEditable("suspended") shouldBe true
    List("completed", "delivered", "cancelled").map(OrderStatus.isEditable) shouldBe List(false, false, false)

  test("the labels are Italian, unknown values pass through"):
    OrderStatus.label("in_progress") shouldBe "In corso"
    OrderStatus.label("paused") shouldBe "In pausa"
    OrderStatus.label("mystery") shouldBe "mystery"

  test("each status offers its own transitions, in button order"):
    OrderStatus.transitions("in_progress").map(_._1) shouldBe List("suspend", "complete")
    OrderStatus.transitions("suspended").map(_._1) shouldBe List("reactivate", "complete")
    OrderStatus.transitions("completed").map(_._1) shouldBe List("deliver", "reopen")
    OrderStatus.transitions("cancelled").map(_._2) shouldBe List("Riapri")
    OrderStatus.transitions("delivered") shouldBe Nil

  test("completing, delivering and cancelling ask first, naming the order"):
    OrderStatus.confirmation("complete", "ORD-7").map(_._1) shouldBe Some("Completare l'ordine?")
    OrderStatus.confirmation("deliver", "ORD-7").map(_._2).exists(_.contains("ORD-7")) shouldBe true
    OrderStatus.confirmation("cancel", "ORD-7").map(_._1) shouldBe Some("Annullare l'ordine?")

  test("the other transitions run at once"):
    List("suspend", "reactivate", "reopen").flatMap(OrderStatus.confirmation(_, "ORD-7")) shouldBe Nil
end OrderStatusSpec
