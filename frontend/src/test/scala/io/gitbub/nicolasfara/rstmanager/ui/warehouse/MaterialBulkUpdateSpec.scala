package io.gitbub.nicolasfara.rstmanager.ui.warehouse

import io.github.nicolasfara.rstmanager.api.Dtos.{ ApiError, MaterialBulkUpdateResponse, MaterialChangeDto }
import io.github.nicolasfara.rstmanager.api.list.ListSearch

import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import MaterialBulkUpdate.*

/** Unit tests for the pure state of the bulk material update page: check, stale responses, apply gating, and the texts. */
final class MaterialBulkUpdateSpec extends AnyFunSuite with Matchers:

  // strictEquality: `shouldBe` compares states structurally, so it needs CanEqual instances.
  private given CanEqual[State[String], State[String]] = CanEqual.derived

  private val change = MaterialChangeDto("TES-001", "Tessuto blu", List("Prezzo cliente 10,00 → 10,50", "Giacenza 40 → 38 (−2)"))
  private val summary = MaterialBulkUpdateResponse(true, 2, 1, 30, List("NUOVO"), Nil, Nil, List(change))
  private val nothing = MaterialBulkUpdateResponse(true, 0, 0, 32)
  private val rejected = ApiError(rejectedCode, "Aggiornamento annullato: nessun materiale è stato salvato.", List("Riga 2, CODICE: obbligatorio"))

  private val start: State[String] = initial[String]

  test("a fresh state has no file and allows nothing"):
    start.phase shouldBe Phase.Idle
    start.busy shouldBe false
    start.canApply shouldBe false
    start.startApply shouldBe None

  test("choosing an xlsx file starts its check, any other file is refused at once"):
    val chosen = start.choose("file-1", "aggiornamento.xlsx")
    chosen.phase shouldBe Phase.Checking
    chosen.needsCheck shouldBe true
    chosen.busy shouldBe true
    chosen.file shouldBe Some("file-1")
    val wrong = start.choose("file-1", "aggiornamento.csv")
    wrong.needsCheck shouldBe false
    wrong.phase match
      case Phase.Rejected(error) => error.code shouldBe "invalid-file"
      case other => fail(s"unexpected phase $other")

  test("a check with updates enables the apply, one without updates or a refused one does not"):
    val chosen = start.choose("file-1", "a.xlsx")
    val ok = chosen.checked(chosen.selection, Right(summary))
    ok.phase shouldBe Phase.Checked(summary)
    ok.canApply shouldBe true
    val none = chosen.checked(chosen.selection, Right(nothing))
    none.canApply shouldBe false
    none.startApply shouldBe None
    chosen.checked(chosen.selection, Left(rejected)).phase shouldBe Phase.Rejected(rejected)

  test("the check of a file replaced meanwhile is dropped"):
    val first = start.choose("file-1", "a.xlsx")
    val second = first.choose("file-2", "b.xlsx")
    second.checked(first.selection, Right(summary)) shouldBe second
    second.checked(second.selection, Right(summary)).phase shouldBe Phase.Checked(summary)

  test("the apply sends the checked file and locks the page until it answers"):
    val chosen = start.choose("file-1", "a.xlsx")
    val checked = chosen.checked(chosen.selection, Right(summary))
    val (applying, file) = checked.startApply.getOrElse(fail("apply not allowed"))
    file shouldBe "file-1"
    applying.phase shouldBe Phase.Applying(summary)
    applying.applying shouldBe true
    applying.busy shouldBe true
    applying.canApply shouldBe false
    applying.startApply shouldBe None
    applying.choose("file-2", "b.xlsx") shouldBe applying
    val done = summary.copy(dryRun = false)
    applying.applied(applying.selection, Right(done)).phase shouldBe Phase.Applied(done)
    applying.applied(applying.selection, Left(rejected)).phase shouldBe Phase.Rejected(rejected)
    applying.applied(applying.selection - 1, Right(done)) shouldBe applying

  test("reset forgets the file and drops late responses"):
    val chosen = start.choose("file-1", "a.xlsx")
    val reset = chosen.reset
    reset.phase shouldBe Phase.Idle
    reset.file shouldBe None
    reset.checked(chosen.selection, Right(summary)) shouldBe reset

  test("the search fields are code, description, and change lines"):
    ListSearch.materialChange(change) shouldBe List("TES-001", "Tessuto blu", "Prezzo cliente 10,00 → 10,50", "Giacenza 40 → 38 (−2)")

  test("texts agree in number"):
    applyLabel(1) shouldBe "Applica 1 aggiornamento"
    applyLabel(12) shouldBe "Applica 12 aggiornamenti"
    summaryText(summary) shouldBe "2 materiali da aggiornare (1 rettifica di giacenza), 30 invariati"
    summaryText(MaterialBulkUpdateResponse(true, 1, 0, 1)) shouldBe "1 materiale da aggiornare, 1 invariato"
    ignoredText(summary.copy(ignored = List("X"))) shouldBe "1 materiale non verrà aggiornato per errori"
    ignoredText(summary.copy(ignored = List("X", "Y"))) shouldBe "2 materiali non verranno aggiornati per errori"
    confirmationText(summary) shouldBe "Aggiornati 2 materiali. Registrata 1 rettifica di giacenza. 1 codice sconosciuto ignorato."
    confirmationText(MaterialBulkUpdateResponse(false, 1, 3, 0, List("A", "B"), List("C", "D"))) shouldBe
      "Aggiornato 1 materiale. Registrate 3 rettifiche di giacenza. 2 codici sconosciuti ignorati. 2 materiali ignorati per errori."
    confirmationText(nothing) shouldBe "Aggiornati 0 materiali."

  test("statusText and applyButtonText explain each phase"):
    statusText(Phase.Idle) shouldBe "Scegli un file .xlsx da verificare."
    statusText(Phase.Checked(summary)) shouldBe "Pronto: 2 materiali da aggiornare."
    statusText(Phase.Checked(nothing)) shouldBe "Nessun materiale da aggiornare."
    statusText(Phase.Applying(summary)) shouldBe "Aggiornamento in corso…"
    statusText(Phase.Applied(summary)) shouldBe "Aggiornamento completato."
    applyButtonText(Phase.Checked(summary)) shouldBe "Applica 2 aggiornamenti"
    applyButtonText(Phase.Checked(nothing)) shouldBe "Applica"
    applyButtonText(Phase.Applying(summary)) shouldBe "Aggiornamento…"
    applyButtonText(Phase.Idle) shouldBe "Applica"
end MaterialBulkUpdateSpec
