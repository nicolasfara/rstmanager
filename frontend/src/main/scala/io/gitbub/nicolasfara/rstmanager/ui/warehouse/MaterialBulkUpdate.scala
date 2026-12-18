package io.gitbub.nicolasfara.rstmanager.ui.warehouse

import io.gitbub.nicolasfara.rstmanager.api.Dtos.{ ApiError, MaterialBulkUpdateResponse }

/**
 * Pure (DOM-free) state of the "Aggiorna materiali da Excel" page: the chosen update workbook, the outcome of its check (a dry run of the update),
 * and the upload that applies it.
 *
 * `F` is the file handle: a `dom.File` in the page, any value in tests. As in [[MaterialImport]], every choice of a file (and every reset) bumps
 * `selection`, and a response is applied only when it carries the selection it was sent for. "Applica" is possible only after a successful check of
 * the current file that would update at least one material; the materials with problems and the unknown codes are left out, the others are updated.
 */
object MaterialBulkUpdate:

  /** Error code of a file refused as a whole: expected feedback, shown on the page only. Shared with the import, which refuses files the same way. */
  val rejectedCode: String = MaterialImport.rejectedCode

  enum Phase derives CanEqual:
    /** No file chosen yet. */
    case Idle

    /** The dry run of the chosen file is in flight. */
    case Checking

    /** The dry run succeeded: what the upload would change. */
    case Checked(summary: MaterialBulkUpdateResponse)

    /** The file was refused as a whole, or the request failed: nothing was saved. */
    case Rejected(error: ApiError)

    /** The upload of a checked file is in flight. */
    case Applying(summary: MaterialBulkUpdateResponse)

    /** The upload succeeded. */
    case Applied(summary: MaterialBulkUpdateResponse)
  end Phase

  final case class State[F](selection: Int, file: Option[F], fileName: String, phase: Phase):

    /** A request is in flight: the apply button stays disabled. */
    def busy: Boolean = phase match
      case Phase.Checking | Phase.Applying(_) => true
      case _ => false

    /** The upload is in flight: the file cannot be changed and the page cannot be left without asking. */
    def applying: Boolean = phase match
      case Phase.Applying(_) => true
      case _ => false

    /** The checked file would update something: "Applica" is enabled. */
    def canApply: Boolean = phase match
      case Phase.Checked(summary) => summary.updated > 0
      case _ => false

    /** Chooses `file` (named `name`) and starts its check; a file that is not `.xlsx` is refused at once. Ignored during an upload. */
    def choose(chosen: F, name: String): State[F] =
      if applying then this
      else
        val phase = if isXlsx(name) then Phase.Checking else Phase.Rejected(notXlsx)
        State(selection + 1, Some(chosen), name, phase)

    /** True when the page must send the dry run of the current file. */
    def needsCheck: Boolean = phase match
      case Phase.Checking => true
      case _ => false

    /** Applies the dry run outcome sent for `forSelection`; a stale one (another file chosen since) is dropped. */
    def checked(forSelection: Int, result: Either[ApiError, MaterialBulkUpdateResponse]): State[F] =
      phase match
        case Phase.Checking if forSelection == selection => copy(phase = result.fold(Phase.Rejected(_), Phase.Checked(_)))
        case _ => this

    /** Starts the upload of the checked file: the next state and the file to send, `None` when the upload is not allowed now. */
    def startApply: Option[(State[F], F)] =
      phase match
        case Phase.Checked(summary) if summary.updated > 0 => file.map(f => (copy(phase = Phase.Applying(summary)), f))
        case _ => None

    /** Applies the upload outcome sent for `forSelection`. */
    def applied(forSelection: Int, result: Either[ApiError, MaterialBulkUpdateResponse]): State[F] =
      phase match
        case Phase.Applying(_) if forSelection == selection => copy(phase = result.fold(Phase.Rejected(_), Phase.Applied(_)))
        case _ => this

    /** Back to no file; `selection` keeps growing so late responses are still dropped. */
    def reset: State[F] = State(selection + 1, None, "", Phase.Idle)
  end State

  def initial[F]: State[F] = State(0, None, "", Phase.Idle)

  private val notXlsx = ApiError("invalid-file", "Scegli un file Excel in formato .xlsx.", Nil)

  private def isXlsx(name: String): Boolean = name.trim.nn.toLowerCase.nn.endsWith(".xlsx")

  // ---- Texts -------------------------------------------------------------------------------------

  private def count(n: Int, one: String, many: String): String = if n == 1 then s"1 $one" else s"$n $many"

  /** The confirm button: `"Applica 12 aggiornamenti"`. */
  def applyLabel(updated: Int): String = s"Applica ${count(updated, "aggiornamento", "aggiornamenti")}"

  /** The text of the confirm button in `phase`: busy during the upload, the count once a check found updates, else just "Applica". */
  def applyButtonText(phase: Phase): String = phase match
    case Phase.Applying(_) => "Aggiornamento…"
    case Phase.Checked(summary) if summary.updated > 0 => applyLabel(summary.updated)
    case _ => "Applica"

  /** The one-line state of the page next to the buttons, which explains a disabled "Applica". */
  def statusText(phase: Phase): String = phase match
    case Phase.Idle => "Scegli un file .xlsx da verificare."
    case Phase.Checking => "Verifica del file in corso…"
    case Phase.Checked(summary) if summary.updated == 0 => "Nessun materiale da aggiornare."
    case Phase.Checked(summary) =>
      if summary.updated == 1 then "Pronto: 1 materiale da aggiornare." else s"Pronto: ${summary.updated} materiali da aggiornare."
    case Phase.Applying(_) => "Aggiornamento in corso…"
    case Phase.Applied(_) => "Aggiornamento completato."
    case Phase.Rejected(_) => "File non caricabile: correggilo e sceglilo di nuovo."

  /** `"12 materiali da aggiornare (3 rettifiche di giacenza), 340 invariati"`. */
  def summaryText(summary: MaterialBulkUpdateResponse): String =
    val adjusted = if summary.adjusted == 0 then "" else s" (${count(summary.adjusted, "rettifica", "rettifiche")} di giacenza)"
    s"${count(summary.updated, "materiale da aggiornare", "materiali da aggiornare")}$adjusted, ${count(summary.unchanged, "invariato", "invariati")}"

  /** `"9 materiali non verranno aggiornati per errori"`, shown after a check that left some materials out. */
  def ignoredText(summary: MaterialBulkUpdateResponse): String =
    if summary.ignored.size == 1 then "1 materiale non verrà aggiornato per errori"
    else s"${summary.ignored.size} materiali non verranno aggiornati per errori"

  /**
   * The confirmation shown after an upload: `"Aggiornati 12 materiali. Registrate 3 rettifiche di giacenza. 2 codici sconosciuti ignorati. 1
   * materiale ignorato per errori."`.
   */
  def confirmationText(summary: MaterialBulkUpdateResponse): String =
    val materials = if summary.updated == 1 then "Aggiornato 1 materiale." else s"Aggiornati ${summary.updated} materiali."
    val adjusted = summary.adjusted match
      case 0 => None
      case 1 => Some("Registrata 1 rettifica di giacenza.")
      case n => Some(s"Registrate $n rettifiche di giacenza.")
    val unknown = summary.unknown.size match
      case 0 => None
      case 1 => Some("1 codice sconosciuto ignorato.")
      case n => Some(s"$n codici sconosciuti ignorati.")
    val ignored = summary.ignored.size match
      case 0 => None
      case 1 => Some("1 materiale ignorato per errori.")
      case n => Some(s"$n materiali ignorati per errori.")
    (materials :: adjusted.toList ::: unknown.toList ::: ignored.toList).mkString(" ")
end MaterialBulkUpdate
