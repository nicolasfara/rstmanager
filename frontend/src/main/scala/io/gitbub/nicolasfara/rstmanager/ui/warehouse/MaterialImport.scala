package io.gitbub.nicolasfara.rstmanager.ui.warehouse

import io.gitbub.nicolasfara.rstmanager.api.Dtos.{ ApiError, MaterialImportResponse }

/**
 * Pure (DOM-free) state of the "Carica materiali da Excel" dialog: the chosen file, the outcome of its check (a dry run of the import), and the
 * upload.
 *
 * `F` is the file handle: a `dom.File` in the dialog, any value in tests. Every choice of a file (and every reset) bumps `selection`, and a response
 * is applied only when it carries the selection it was sent for, so the answer about a file replaced meanwhile is dropped. "Carica" is possible only
 * after a successful check of the current file that would create at least one material; the materials with problems are then left out, and the others
 * are loaded.
 */
object MaterialImport:

  /**
   * Error code of a file refused as a whole (not a workbook, too big, missing headers, no rows…): expected feedback, shown in the dialog only (not as
   * a global error). Problems of single materials do not refuse the file: they come back in the summary.
   */
  val rejectedCode: String = "import-rejected"

  enum Phase derives CanEqual:
    /** No file chosen yet. */
    case Idle

    /** The dry run of the chosen file is in flight. */
    case Checking

    /** The dry run succeeded: what the upload would do. */
    case Checked(summary: MaterialImportResponse)

    /** The file was refused as a whole, or the request failed: nothing was saved. */
    case Rejected(error: ApiError)

    /** The upload of a checked file is in flight. */
    case Importing(summary: MaterialImportResponse)

    /** The upload succeeded. */
    case Imported(summary: MaterialImportResponse)
  end Phase

  final case class State[F](selection: Int, file: Option[F], fileName: String, phase: Phase):

    /** A request is in flight: the upload button stays disabled. */
    def busy: Boolean = phase match
      case Phase.Checking | Phase.Importing(_) => true
      case _ => false

    /** The upload is in flight: the file cannot be changed and the dialog cannot be closed. */
    def importing: Boolean = phase match
      case Phase.Importing(_) => true
      case _ => false

    /** The checked file would create something: "Carica" is enabled. */
    def canImport: Boolean = phase match
      case Phase.Checked(summary) => summary.created.nonEmpty
      case _ => false

    /**
     * Chooses `file` (named `name`) and starts its check. A file that is not an `.xlsx` workbook is refused at once, without a request. Ignored
     * during an upload.
     */
    def choose(chosen: F, name: String): State[F] =
      if importing then this
      else
        val phase = if isXlsx(name) then Phase.Checking else Phase.Rejected(notXlsx)
        State(selection + 1, Some(chosen), name, phase)

    /** True when the dialog must send the dry run of the current file. */
    def needsCheck: Boolean = phase match
      case Phase.Checking => true
      case _ => false

    /** Applies the dry run outcome sent for `forSelection`; a stale one (another file chosen since) is dropped. */
    def checked(forSelection: Int, result: Either[ApiError, MaterialImportResponse]): State[F] =
      phase match
        case Phase.Checking if forSelection == selection => copy(phase = result.fold(Phase.Rejected(_), Phase.Checked(_)))
        case _ => this

    /** Starts the upload of the checked file: the next state and the file to send, `None` when the upload is not allowed now. */
    def startImport: Option[(State[F], F)] =
      phase match
        case Phase.Checked(summary) if summary.created.nonEmpty => file.map(f => (copy(phase = Phase.Importing(summary)), f))
        case _ => None

    /** Applies the upload outcome sent for `forSelection`. */
    def imported(forSelection: Int, result: Either[ApiError, MaterialImportResponse]): State[F] =
      phase match
        case Phase.Importing(_) if forSelection == selection => copy(phase = result.fold(Phase.Rejected(_), Phase.Imported(_)))
        case _ => this

    /** Back to no file, as when the dialog is reopened; `selection` keeps growing so late responses are still dropped. */
    def reset: State[F] = State(selection + 1, None, "", Phase.Idle)
  end State

  def initial[F]: State[F] = State(0, None, "", Phase.Idle)

  private val notXlsx = ApiError("invalid-file", "Scegli un file Excel in formato .xlsx.", Nil)

  private def isXlsx(name: String): Boolean = name.trim.nn.toLowerCase.nn.endsWith(".xlsx")

  // ---- Texts -------------------------------------------------------------------------------------

  private def count(n: Int, one: String, many: String): String = if n == 1 then s"1 $one" else s"$n $many"

  /** The one-line state of the page next to the buttons, which explains a disabled "Carica" (the phase panel above has the details). */
  def statusText(phase: Phase): String = phase match
    case Phase.Idle => "Scegli un file .xlsx da verificare."
    case Phase.Checking => "Verifica del file in corso…"
    case Phase.Checked(summary) if summary.created.isEmpty => "Nessun materiale nuovo da caricare."
    case Phase.Checked(summary) =>
      if summary.created.size == 1 then "Pronto: 1 materiale da caricare." else s"Pronto: ${summary.created.size} materiali da caricare."
    case Phase.Importing(_) => "Caricamento in corso…"
    case Phase.Imported(_) => "Caricamento completato."
    case Phase.Rejected(_) => "File non caricabile: correggilo e sceglilo di nuovo."

  /** `"359 materiali nuovi, 380 MPN"`. */
  def summaryText(summary: MaterialImportResponse): String =
    s"${count(summary.created.size, "materiale nuovo", "materiali nuovi")}, ${count(summary.mpns, "MPN", "MPN")}"

  /** `"9 materiali non verranno caricati per errori"`, shown after a check that left some materials out. */
  def ignoredText(summary: MaterialImportResponse): String =
    if summary.ignored.size == 1 then "1 materiale non verrà caricato per errori"
    else s"${summary.ignored.size} materiali non verranno caricati per errori"

  /**
   * The confirmation shown after an upload: `"Caricati 350 materiali (368 MPN). Creati 12 fornitori. 3 codici già presenti saltati. 9 materiali
   * ignorati per errori."`.
   */
  def confirmationText(summary: MaterialImportResponse): String =
    val materials =
      if summary.created.size == 1 then s"Caricato 1 materiale (${count(summary.mpns, "MPN", "MPN")})."
      else s"Caricati ${summary.created.size} materiali (${count(summary.mpns, "MPN", "MPN")})."
    val suppliers = summary.newSuppliers.size match
      case 0 => None
      case 1 => Some("Creato 1 fornitore.")
      case n => Some(s"Creati $n fornitori.")
    val skipped = summary.skipped.size match
      case 0 => None
      case 1 => Some("1 codice già presente saltato.")
      case n => Some(s"$n codici già presenti saltati.")
    val ignored = summary.ignored.size match
      case 0 => None
      case 1 => Some("1 materiale ignorato per errori.")
      case n => Some(s"$n materiali ignorati per errori.")
    (materials :: suppliers.toList ::: skipped.toList ::: ignored.toList).mkString(" ")
end MaterialImport
