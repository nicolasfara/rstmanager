package io.gitbub.nicolasfara.rstmanager.ui.warehouse

import scala.concurrent.ExecutionContext.Implicits.global

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.api.Dtos.*
import io.gitbub.nicolasfara.rstmanager.ui.{ AppBus, ErrorCenter, NavigationGuard, Pagination, Paging }
import io.gitbub.nicolasfara.rstmanager.ui.Components.*
import io.gitbub.nicolasfara.rstmanager.ui.warehouse.MaterialBulkUpdate.Phase
import org.scalajs.dom

/**
 * The "Aggiorna materiali da Excel" page (Admin), shown in place of the materials list, modelled on [[MaterialImportView]]: explains how to edit the
 * update workbook ("Scarica per aggiornare"), checks the chosen `.xlsx` file at once with a dry run, previews what the upload would change (counters,
 * problems, and the changes of each material, searched and paginated), and applies it with "Applica N aggiornamenti", disabled until a check found
 * something to update.
 *
 * The state rules live in [[MaterialBulkUpdate]]. After an upload it calls [[AppBus.mutatedWarehouse]] and hands the summary to `onApplied`, which
 * goes back to the list. During the upload "Annulla" is disabled and leaving the page asks first: leaving does not stop the upload.
 */
object MaterialBulkUpdateView:

  private val xlsxAccept = ".xlsx,application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"

  /** The page; `onExit` goes back to the list, `onApplied` receives the outcome of a successful upload (even after leaving during it). */
  def apply(onExit: () => Unit, onApplied: MaterialBulkUpdateResponse => Unit): HtmlElement =
    val state = Var(MaterialBulkUpdate.initial[dom.File])
    val query = Var("")
    val pager = Pagination(Paging.defaultPageSize)
    val leave: () => Unit = () => if state.now().applying then NavigationGuard.request(onExit) else onExit()

    def check(): Unit =
      val current = state.now()
      current.file.filter(_ => current.needsCheck).foreach { file =>
        ApiClient.bulkUpdateMaterials(file, true).foreach { result =>
          result.left.foreach(reportUnexpected("Verifica file di aggiornamento"))
          state.update(_.checked(current.selection, result))
        }
      }

    def choose(file: dom.File): Unit =
      state.update(_.choose(file, file.name))
      query.set("")
      pager.reset()
      check()

    def upload(): Unit =
      state.now().startApply.foreach { (next, file) =>
        state.set(next)
        ApiClient.bulkUpdateMaterials(file, false).foreach { result =>
          state.update(_.applied(next.selection, result))
          // A failed upload may have touched the warehouse before being compensated: refresh anyway.
          AppBus.mutatedWarehouse()
          result match
            case Right(summary) => onApplied(summary)
            case Left(err) => reportUnexpected("Aggiornamento materiali")(err)
        }
      }

    formPage(
      PageHeader(
        "← Torna ai materiali",
        leave,
        Signal.fromValue("Aggiorna materiali da Excel"),
        context = List("Magazzino", "Materiali"),
        requiredLegend = false,
        initialFocus = PageFocus.FirstField,
      ),
    )(
      NavigationGuard.guard(
        "Uscire durante l'aggiornamento?",
        "Aggiornamento in corso: uscire ora non annulla l'aggiornamento.",
        () => state.now().applying,
      ),
      formColumn(
        formSection("Istruzioni", "Il file viene verificato appena lo scegli, senza salvare niente.")(instructions),
        formSection("File Excel", "")(
          filePicker(state.signal, choose),
          div(aria.live := "polite", child <-- state.signal.map(_.phase).distinct.map(renderPhase(_, query, pager))),
        ),
        stickyActionBar(
          p(aria.live := "polite", cls := "text-xs", child.text <-- state.signal.map(s => statusText(s.phase))),
          applyActions(state.signal, leave, () => upload()),
        ),
      ),
    )
  end apply

  /** A refused file is expected feedback, shown on the page; anything else also goes to the error center. */
  private def reportUnexpected(context: String)(err: ApiError): Unit =
    if err.code != MaterialBulkUpdate.rejectedCode then ErrorCenter.report(context, err)

  /** The one-line state of the page next to the buttons, which explains a disabled "Applica". */
  private[warehouse] def statusText(phase: Phase): String = phase match
    case Phase.Idle => "Scegli un file .xlsx da verificare."
    case Phase.Checking => "Verifica del file in corso…"
    case Phase.Checked(summary) if summary.updated == 0 => "Nessun materiale da aggiornare."
    case Phase.Checked(summary) =>
      if summary.updated == 1 then "Pronto: 1 materiale da aggiornare." else s"Pronto: ${summary.updated} materiali da aggiornare."
    case Phase.Applying(_) => "Aggiornamento in corso…"
    case Phase.Applied(_) => "Aggiornamento completato."
    case Phase.Rejected(_) => "File non caricabile: correggilo e sceglilo di nuovo."

  /** "Annulla" (disabled during the upload) and "Applica N aggiornamenti" (enabled only once a check found something to update). */
  private def applyActions(state: Signal[MaterialBulkUpdate.State[dom.File]], onCancel: () => Unit, onApply: () => Unit): HtmlElement =
    div(
      cls := "ml-auto flex items-center gap-2 *:min-h-10 *:min-w-24 md:*:min-h-0",
      button(
        tpe := "button",
        cls := s"$btnGhost justify-center disabled:opacity-50",
        "Annulla",
        disabled <-- state.map(_.applying),
        onClick --> (_ => onCancel()),
      ),
      button(
        tpe := "button",
        cls := s"$btnPrimary justify-center",
        disabled <-- state.map(s => !s.canApply || s.busy),
        aria.busy <-- state.map(_.applying),
        child.text <-- state.map(s =>
          s.phase match
            case Phase.Applying(_) => "Aggiornamento…"
            case Phase.Checked(summary) if summary.updated > 0 => MaterialBulkUpdate.applyLabel(summary.updated)
            case _ => "Applica",
        ),
        onClick --> (_ => onApply()),
      ),
    )

  private def instructions: HtmlElement =
    div(
      cls := "text-sm text-slate-600",
      ol(
        cls := "list-decimal space-y-0.5 pl-5",
        li("Scarica il file con «Scarica per aggiornare»: contiene tutti i materiali attivi, una riga per MPN, con la giacenza attuale."),
        li("Modifica prezzi, campi e GIACENZA, anche con formule (es. =E2*1,05 per aumentare un prezzo del 5%)."),
        li("Ricarica il file qui: vedi l'anteprima delle modifiche e le applichi con «Applica»."),
      ),
      p(cls := "mt-3", "Regole:"),
      ul(
        cls := "mt-1 list-disc space-y-0.5 pl-5",
        li("Si aggiornano solo i codici già presenti: i codici sconosciuti sono segnalati e ignorati (per crearli usa «Carica da Excel»)."),
        li("I materiali assenti dal file restano invariati."),
        li("Le righe con FORNITORE e CODICE MPN aggiungono o aggiornano gli MPN; gli MPN assenti dal file non vengono rimossi."),
        li("TIPOLOGIA o NOTE vuote svuotano il campo."),
        li("GIACENZA vuota lascia la giacenza invariata; altrimenti la differenza viene registrata come rettifica con data di oggi."),
        li("I materiali con errori non vengono aggiornati (sono ignorate tutte le righe di quel CODICE); gli altri sì."),
      ),
      div(
        cls := "mt-3 rounded-md border border-amber-200 bg-amber-50 p-3 text-xs text-amber-800",
        "La GIACENZA del file è confrontata con la giacenza al momento del caricamento: i movimenti registrati dopo aver scaricato il file non sono " +
          "considerati nel file. Scarica un file nuovo prima di aggiornare le giacenze.",
      ),
    )

  /**
   * A button-styled label around a visually hidden file input, with the chosen file name next to it. The input is emptied after every choice, so
   * choosing the same file again (e.g. after fixing it in Excel) checks it again.
   */
  private def filePicker(state: Signal[MaterialBulkUpdate.State[dom.File]], choose: dom.File => Unit): HtmlElement =
    div(
      cls := "flex flex-wrap items-center gap-3",
      label(
        cls := s"$btnGhost min-h-10 md:min-h-0 has-[:focus-visible]:ring-2 has-[:focus-visible]:ring-slate-500",
        cls <-- state.map(s => if s.applying then "pointer-events-none opacity-50" else "cursor-pointer"),
        "Scegli file .xlsx…",
        input(
          typ := "file",
          accept := xlsxAccept,
          cls := "sr-only",
          disabled <-- state.map(_.applying),
          inContext { el =>
            onChange.mapToFiles --> { files =>
              files.headOption.foreach(choose)
              el.ref.value = ""
            }
          },
        ),
      ),
      span(
        cls := "min-w-0 truncate text-sm text-slate-500",
        child.text <-- state.map(s => if s.fileName.isEmpty then "Nessun file scelto" else s.fileName),
      ),
    )

  private def renderPhase(phase: Phase, query: Var[String], pager: Pagination): HtmlElement = phase match
    case Phase.Idle => div(cls := "text-sm text-slate-500", "Scegli il file: viene verificato subito, senza salvare niente.")
    case Phase.Checking => div(cls := "flex items-center gap-2 text-sm text-slate-500", spinner, "Verifica del file in corso…")
    case Phase.Checked(summary) => summaryView(summary, query, pager)
    case Phase.Applying(summary) =>
      div(
        summaryView(summary, query, pager),
        div(cls := "mt-2 flex items-center gap-2 text-sm text-slate-500", spinner, "Aggiornamento in corso…"),
      )
    case Phase.Applied(summary) => div(cls := "text-sm text-slate-600", MaterialBulkUpdate.confirmationText(summary))
    case Phase.Rejected(error) =>
      div(
        cls := "max-h-96 overflow-y-auto",
        Option.when(error.details.size > 1)(div(cls := "mb-1 text-xs text-slate-500", s"${error.details.size} problemi trovati")),
        errorBanner(error),
      )

  private def counter(label: String, value: Int, tone: String): HtmlElement =
    div(
      cls := s"rounded-md border px-3 py-2 $tone",
      div(cls := "text-lg font-semibold tabular-nums", value.toString),
      div(cls := "text-xs", label),
    )

  private def summaryView(summary: MaterialBulkUpdateResponse, query: Var[String], pager: Pagination): HtmlElement =
    val neutral = "border-slate-200 text-slate-700"
    val warning = "border-amber-200 bg-amber-50 text-amber-800"
    div(
      cls := "space-y-3 rounded-md border border-slate-200 p-3 text-sm",
      div(cls := "font-medium text-slate-800", s"Verifica riuscita: ${MaterialBulkUpdate.summaryText(summary)}."),
      div(
        cls := "grid grid-cols-2 gap-2 sm:grid-cols-5",
        counter("da aggiornare", summary.updated, neutral),
        counter("rettifiche", summary.adjusted, neutral),
        counter("invariati", summary.unchanged, neutral),
        counter("codici sconosciuti", summary.unknown.size, if summary.unknown.isEmpty then neutral else warning),
        counter("ignorati", summary.ignored.size, if summary.ignored.isEmpty then neutral else warning),
      ),
      Option.when(summary.updated == 0)(div(cls := "text-xs text-slate-500", "Nessun materiale da aggiornare: il file coincide con il magazzino.")),
      Option.when(summary.ignored.nonEmpty)(
        div(
          cls := "rounded-md border border-amber-200 bg-amber-50 p-3 text-amber-800",
          div(cls := "font-medium", s"${MaterialBulkUpdate.ignoredText(summary)}."),
          Option.when(summary.updated > 0)(div(cls := "mt-0.5 text-xs", "Con «Applica» vengono aggiornati solo i materiali senza errori.")),
          problemsList(summary),
        ),
      ),
      Option.when(summary.ignored.isEmpty && summary.problems.nonEmpty)(
        div(cls := "rounded-md border border-amber-200 bg-amber-50 p-3 text-amber-800", problemsList(summary)),
      ),
      Option.when(summary.unknown.nonEmpty)(
        detailsTag(
          cls := "text-xs",
          summaryTag(cls := "cursor-pointer font-medium text-slate-600", s"Codici sconosciuti, ignorati (${summary.unknown.size})"),
          div(cls := "mt-1 text-slate-500", "Per creare nuovi materiali usa «Carica da Excel»."),
          ul(cls := "mt-1 max-h-40 list-disc overflow-y-auto pl-5 text-slate-600", summary.unknown.map(code => li(code))),
        ),
      ),
      Option.when(summary.changes.nonEmpty)(changesList(summary.changes, query, pager)),
    )
  end summaryView

  /** The changes of each material, searched by code, description, and change text, and paginated. */
  private def changesList(changes: List[MaterialChangeDto], query: Var[String], pager: Pagination): HtmlElement =
    div(
      cls := "overflow-hidden rounded-md border border-slate-200",
      div(
        cls := "space-y-2 border-b border-slate-100 p-3",
        div(cls := "text-xs font-medium text-slate-600", s"Modifiche per materiale (${changes.size})"),
        div(cls := "w-full sm:w-80", searchBox(query, "Cerca per codice, descrizione, modifica…", pager)),
      ),
      searchedPages(Signal.fromValue(changes), query.signal, MaterialBulkUpdate.searchFields, pager, "Nessuna modifica corrisponde alla ricerca.") {
        shown =>
          ul(
            cls := "divide-y divide-slate-100",
            shown.map { change =>
              li(
                cls := "px-3 py-2",
                div(
                  cls := "flex flex-wrap items-baseline gap-x-2",
                  span(cls := "font-medium text-slate-800", change.code),
                  span(cls := "min-w-0 text-xs text-slate-500", change.description),
                ),
                ul(cls := "mt-0.5 list-disc pl-5 text-xs text-slate-600", change.changes.map(line => li(line))),
              )
            },
          )
      },
    )

  /** The problems of the ignored materials, scrollable, then their codes. */
  private[warehouse] def problemsList(summary: MaterialBulkUpdateResponse): HtmlElement =
    div(
      cls := "mt-2 max-h-96 overflow-y-auto text-xs",
      ul(cls := "list-disc space-y-0.5 pl-5", summary.problems.map(problem => li(problem))),
      Option.when(summary.ignored.nonEmpty)(div(cls := "mt-2", span(cls := "font-medium", "Codici ignorati: "), summary.ignored.mkString(", "))),
    )
end MaterialBulkUpdateView
