package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.ScheduledTaskDto

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import ManufacturingCompletion.*

/** Unit tests for the rules and copy of the manufacturing page. */
final class ManufacturingCompletionSpec extends AnyFunSuite with Matchers:

  private def task(n: Int, status: String, done: Option[Int], expected: Int): ScheduledTaskDto =
    ScheduledTaskDto(
      UUID.fromString(f"00000000-0000-0000-0000-$n%012d").nn,
      UUID.fromString(f"00000000-0000-0000-0001-$n%012d").nn,
      status,
      expected,
      done,
      None,
    )

  private val tasks = List(task(1, "completed", Some(120), 120), task(2, "in_progress", Some(30), 90), task(3, "pending", None, 60))

  test("the progress sums hours done and expected over all tasks"):
    progress(tasks) shouldBe (150, 270)
    progress(Nil) shouldBe (0, 0)

  test("the open tasks are the ones not completed, in order"):
    openTasks(tasks).map(_.status) shouldBe List("in_progress", "pending")

  test("completing every open task completes the manufacturing"):
    completesManufacturing(tasks, Set(tasks(1).id, tasks(2).id)) shouldBe true
    completesManufacturing(tasks, Set(tasks(2).id)) shouldBe false
    completesManufacturing(Nil, Set.empty) shouldBe true

  test("the dependencies dialog counts the task itself in its confirm label"):
    completeWithDependenciesLabel(2) shouldBe "Completa 3 task"

  test("the dependencies dialog names every open dependency"):
    val message = completeWithDependenciesMessage("Stiro", List("Taglio", "Cucitura"), completesManufacturing = false, None)
    message should include("anche 2 task da cui dipende, ancora aperti: Taglio, Cucitura.")
    message should not include "lavorazione"

  test("the dependencies dialog uses the singular for one open dependency"):
    completeWithDependenciesMessage("Stiro", List("Taglio"), completesManufacturing = false, None) should include(
      "anche 1 task da cui dipende, ancora aperto: Taglio.",
    )

  test("the dependencies dialog says when it completes the manufacturing and the order"):
    val manufacturing = completeWithDependenciesMessage("Stiro", List("Taglio"), completesManufacturing = true, None)
    manufacturing should endWith("anche la lavorazione sarà completata.")
    manufacturing should not include "ordine"
    completeWithDependenciesMessage("Stiro", List("Taglio"), completesManufacturing = true, Some("ORD-1")) should endWith(
      "anche l'ordine ORD-1 sarà completato.",
    )

  test("the completion toast counts the dependencies and names what it closed"):
    taskCompletedMessage("Stiro", 0, manufacturingCompleted = false, None) shouldBe "Task «Stiro» completato"
    taskCompletedMessage("Stiro", 1, manufacturingCompleted = false, None) shouldBe "Task «Stiro» completato insieme a 1 dipendenza"
    taskCompletedMessage("Stiro", 2, manufacturingCompleted = true, None) shouldBe
      "Task «Stiro» completato insieme a 2 dipendenze: completata anche la lavorazione"
    taskCompletedMessage("Stiro", 0, manufacturingCompleted = true, Some("ORD-1")) shouldBe
      "Task «Stiro» completato: completati anche la lavorazione e l'ordine ORD-1"

  test("the manufacturing dialog counts and names the open tasks"):
    val message = completeManufacturingMessage(List("Taglio", "Cucitura"), None)
    message should include("anche 2 task ancora aperti: Taglio, Cucitura.")
    message should not include "ordine"

  test("the manufacturing dialog names the order it completes when it is the last open manufacturing"):
    completeManufacturingMessage(List("Taglio"), Some("ORD-1")) should endWith("anche l'ordine ORD-1 sarà completato.")

  test("the manufacturing dialog uses the singular for one open task"):
    completeManufacturingMessage(List("Taglio"), None) should include("anche 1 task ancora aperto: Taglio.")

  test("the manufacturing dialog says when every task is already completed"):
    completeManufacturingMessage(Nil, None) should startWith("Tutti i task sono già completati")
end ManufacturingCompletionSpec
