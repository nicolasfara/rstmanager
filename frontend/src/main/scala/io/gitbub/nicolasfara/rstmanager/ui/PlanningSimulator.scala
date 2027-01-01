package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.concurrent.ExecutionContext.Implicits.global

import io.github.nicolasfara.rstmanager.api.Dtos.*
import io.github.nicolasfara.rstmanager.api.list.SearchTerms

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.Equality.given
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.ui.Components.*

/**
 * The "Simulatore ordine" of the planning page: estimates the first feasible completion date for a hypothetical order (by total hours or by catalog
 * manufacturings) without persisting anything, so existing commitments keep their capacity. Collapsed until opened.
 */
object PlanningSimulator:

  /** The simulator card over the manufacturing `catalogData` loaded by the page. */
  def apply(catalogData: Signal[Option[ApiClient.Result[List[ManufacturingCatalogResponse]]]]): HtmlElement =
    val catalogList: Signal[List[ManufacturingCatalogResponse]] = catalogData.loadedOr(List.empty[ManufacturingCatalogResponse])(identity)
    val simOpen = Var(false)
    val simMode = Var("hours")
    val simHours = Var("")
    // Ordered selection of catalog manufacturing ids; the same template may appear multiple times.
    val simSelected = Var(List.empty[UUID])
    val simRunning = Var(false)
    val simResult = Var(Option.empty[ApiClient.Result[OrderSimulationResponse]])
    // Selection grouped per template with its occurrence count, for the selected-items list.
    val simRows: Signal[List[(ManufacturingCatalogResponse, Int)]] =
      catalogList.combineWith(simSelected.signal).map { case (catalog, selected) =>
        val byId = catalog.map(entry => entry.id -> entry).toMap
        selected.groupBy(identity).toList.flatMap { case (id, occurrences) => byId.get(id).map(_ -> occurrences.size) }.sortBy(_._1.name)
      }
    // Client-side preview of the selected templates' default hours (the backend recomputes them authoritatively).
    val simSelectedMinutes: Signal[Int] = simRows.map(_.map((entry, count) => entry.totalRequiredMinutes * count).sum)

    def simAdd(id: UUID): Unit =
      simSelected.update(_ :+ id)
      simResult.set(None)

    /** Removes one occurrence of the template from the selection. */
    def simRemoveOne(id: UUID): Unit =
      simSelected.update { selected =>
        val index = selected.indexOf(id)
        if index < 0 then selected else selected.patch(index, Nil, 1)
      }
      simResult.set(None)

    /** Removes every occurrence of the template from the selection. */
    def simRemoveAll(id: UUID): Unit =
      simSelected.update(_.filterNot(_ == id))
      simResult.set(None)

    def runSimulation(): Unit =
      def invalid(message: String): Unit = simResult.set(Some(Left(ApiError("invalid", message, Nil))))
      val request = simMode.now() match
        case "hours" =>
          Formats.parseDuration(simHours.now()) match
            case Some(minutes) if minutes >= 1 => Some(OrderSimulationRequest(Some(minutes), None))
            case _ =>
              invalid("Inserisci una durata valida nel formato h:mm (es. 40:00).")
              None
        case _ =>
          val ids = simSelected.now().toList
          if ids.isEmpty then
            invalid("Seleziona almeno una lavorazione.")
            None
          else Some(OrderSimulationRequest(None, Some(ids)))
      request.foreach { req =>
        simRunning.set(true)
        simResult.set(None)
        ApiClient.simulateOrder(req).foreach { result =>
          simRunning.set(false)
          simResult.set(Some(result))
        }
      }
    end runSimulation

    def simModeButton(mode: String, labelText: String): HtmlElement =
      button(
        tpe := "button",
        cls := "rounded-md px-3 py-1.5 text-sm font-medium transition",
        cls <-- simMode.signal.map(current =>
          if current == mode then "bg-slate-900 text-white" else "border border-slate-300 text-slate-600 hover:bg-slate-100",
        ),
        labelText,
        onClick --> { _ =>
          simMode.set(mode)
          simResult.set(None)
        },
      )

    /**
     * Search box over the manufacturing catalog: typing filters by code, name or description (term by term, see [[SearchTerms]]), clicking a match
     * appends one occurrence to the selection. The dropdown stays open after an add (the click keeps the input focused), so the same template can be
     * added multiple times in a row.
     */
    def simCatalogPicker(catalog: List[ManufacturingCatalogResponse]): HtmlElement =
      val maxResults = 8
      val query = Var("")
      val open = Var(false)
      val filtered: Signal[(List[ManufacturingCatalogResponse], Int)] = query.signal.map { typed =>
        val test = SearchTerms.matcher(typed)
        val matches = catalog.filter(entry => test(List(entry.code, entry.name) ++ entry.description.toList))
        (matches.take(maxResults), (matches.size - maxResults).max(0))
      }
      div(
        cls := "relative max-w-md",
        input(
          typ := "text",
          cls := "w-full rounded-md border border-slate-300 px-2.5 py-1.5 text-sm text-slate-800 focus:border-slate-500 focus:outline-none focus:ring-1 focus:ring-slate-500",
          placeholder := "Cerca una lavorazione per nome o codice…",
          controlled(value <-- query.signal, onInput.mapToValue --> { text => query.set(text); open.set(true) }),
          onFocus --> { _ => open.set(true) },
          // Adds happen on the options' mousedown, which fires before this blur.
          onBlur --> { _ => open.set(false) },
          onKeyDown.filter(_.key == "Escape") --> { _ => open.set(false) },
        ),
        child <-- open.signal.combineWith(filtered).map { case (isOpen, options, hiddenCount) =>
          if !isOpen then emptyNode
          else
            div(
              cls := "absolute z-30 mt-1 max-h-56 w-full overflow-y-auto rounded-md border border-slate-200 bg-white shadow-lg",
              if options.isEmpty then div(cls := "px-2.5 py-2 text-sm text-slate-400", "Nessun risultato")
              else
                options.map { entry =>
                  div(
                    cls := "flex cursor-pointer items-center justify-between gap-2 px-2.5 py-1.5 hover:bg-slate-100",
                    div(
                      cls := "min-w-0",
                      div(cls := "truncate text-sm text-slate-700", entry.name),
                      div(cls := "truncate text-xs text-slate-400", entry.code),
                    ),
                    span(cls := "shrink-0 text-xs tabular-nums text-slate-500", s"${Formats.duration(entry.totalRequiredMinutes)}h"),
                    // `mousedown` (not `click`) so it wins over the input's blur; preventDefault keeps the input focused.
                    onMouseDown.preventDefault --> { _ => simAdd(entry.id) },
                  )
                }
              ,
              if hiddenCount > 0 then
                div(
                  cls := "border-t border-slate-100 px-2.5 py-1.5 text-xs text-slate-400",
                  s"… e altri $hiddenCount risultati — continua a digitare per affinare la ricerca",
                )
              else emptyNode,
            )
        },
      )
    end simCatalogPicker

    /**
     * One selected template (`id`) with its occurrence count: − removes one occurrence, + adds one, ✕ removes them all. The row follows `row` in
     * place, so the button just pressed keeps the focus.
     */
    def simSelectedRow(id: UUID, row: Signal[(ManufacturingCatalogResponse, Int)]): HtmlElement =
      val entry = row.map(_._1)
      div(
        cls := "flex items-center justify-between gap-2 rounded-md border border-slate-200 bg-slate-50 px-2.5 py-1.5",
        div(
          cls := "min-w-0",
          div(
            cls := "flex items-baseline gap-1.5",
            span(cls := "truncate text-sm font-medium text-slate-800", child.text <-- entry.map(_.name)),
            child.maybe <-- row.map(_._2).distinct.map { count =>
              Option.when(count > 1)(
                span(cls := "shrink-0 rounded bg-slate-200 px-1.5 text-xs font-semibold tabular-nums text-slate-700", s"×$count"),
              )
            },
          ),
          div(
            cls := "truncate text-xs text-slate-400",
            child.text <-- entry.map(e => s"${e.code} · ${Formats.duration(e.totalRequiredMinutes)}h cad."),
          ),
        ),
        div(
          cls := "flex shrink-0 items-center gap-1",
          button(
            tpe := "button",
            cls := btnSmall,
            aria.label := "Togli un'occorrenza",
            title := "Togli un'occorrenza",
            "−",
            onClick --> (_ => simRemoveOne(id)),
          ),
          button(
            tpe := "button",
            cls := btnSmall,
            aria.label := "Aggiungi un'occorrenza",
            title := "Aggiungi un'occorrenza",
            "+",
            onClick --> (_ => simAdd(id)),
          ),
          button(
            tpe := "button",
            cls := btnDanger,
            aria.label := "Rimuovi dalla simulazione",
            title := "Rimuovi dalla simulazione",
            "✕",
            onClick --> (_ => simRemoveAll(id)),
          ),
        ),
      )
    end simSelectedRow

    def simResultBanner(response: OrderSimulationResponse): HtmlElement =
      if response.feasible then
        div(
          cls := "rounded-md border border-emerald-200 bg-emerald-50 p-3",
          div(
            cls := "flex flex-wrap items-baseline gap-x-2 gap-y-1",
            span(cls := "text-sm font-semibold text-emerald-800", "Prima data utile:"),
            span(
              cls := "text-base font-bold tabular-nums text-emerald-900",
              response.estimatedCompletionDate.map(Formats.date).getOrElse("—"),
            ),
          ),
          div(
            cls := "mt-1 flex flex-wrap gap-x-4 gap-y-0.5 text-xs text-emerald-700",
            response.startDate.map(start => span(s"Inizio lavori: ${Formats.date(start)}")).getOrElse(emptyNode),
            span(s"Ore da pianificare: ${Formats.duration(response.totalMinutes)}h"),
          ),
          p(
            cls := "mt-1.5 text-xs text-emerald-600",
            "Stima calcolata con la capacità residua: gli ordini già pianificati mantengono le loro assegnazioni.",
          ),
        )
      else
        div(
          cls := "rounded-md border border-rose-200 bg-rose-50 p-3",
          div(cls := "text-sm font-semibold text-rose-800", "Non pianificabile con la forza lavoro attuale"),
          if response.reasons.nonEmpty then ul(cls := "mt-1 list-disc pl-5 text-xs text-rose-700", response.reasons.map(reason => li(reason.message)))
          else emptyNode,
        )

    val simulatorSection: HtmlElement =
      card(
        div(
          cls := "flex cursor-pointer items-center justify-between px-4 py-3",
          cls <-- simOpen.signal.map(open => if open then "border-b border-slate-100" else ""),
          onClick --> (_ => simOpen.update(!_)),
          div(
            div(cls := "text-sm font-semibold text-slate-800", "Simulatore ordine"),
            div(
              cls := "text-xs text-slate-400",
              "Stima la prima data utile di consegna per un nuovo ordine, senza modificare la pianificazione.",
            ),
          ),
          span(cls := "text-slate-400", child.text <-- simOpen.signal.map(open => if open then "▲" else "▼")),
        ),
        child <-- simOpen.signal.map { open =>
          if !open then emptyNode
          else
            div(
              cls := "space-y-3 p-4",
              div(cls := "flex gap-2", simModeButton("hours", "Ore totali"), simModeButton("manufacturings", "Lavorazioni dal catalogo")),
              child <-- simMode.signal.distinct.map {
                case "hours" =>
                  div(
                    cls := "max-w-xs",
                    field("Ore complessive stimate (h:mm)", textInput(simHours, "es. 40:00")),
                  )
                case _ =>
                  div(
                    child <-- catalogData.map {
                      case None => spinner
                      case Some(Left(err)) => errorBanner(err)
                      case Some(Right(Nil)) => emptyState("Nessuna lavorazione a catalogo.")
                      case Some(Right(catalog)) =>
                        div(
                          cls := "space-y-2",
                          simCatalogPicker(catalog.sortBy(_.name)),
                          div(
                            child.maybe <-- simRows
                              .map(_.isEmpty)
                              .distinct
                              .map(
                                Option.when(_)(
                                  div(cls := "text-xs text-slate-400", "Nessuna lavorazione selezionata: cerca e clicca per aggiungerla."),
                                ),
                              ),
                            // Keyed by template, so a row survives its own −/+ (and keeps the focus of the button pressed).
                            div(
                              cls := "grid grid-cols-1 gap-2 sm:grid-cols-2 lg:grid-cols-3",
                              children <-- simRows.split(_._1.id)((id, _, row) => simSelectedRow(id, row)),
                            ),
                          ),
                          div(
                            cls := "text-xs text-slate-500",
                            child.text <-- simSelected.signal.combineWith(simSelectedMinutes).map { case (selected, minutes) =>
                              if selected.isEmpty then ""
                              else s"${selected.size} lavorazioni selezionate · ${Formats.duration(minutes)}h stimate da catalogo"
                            },
                          ),
                        )
                    },
                  )
              },
              div(
                button(
                  tpe := "button",
                  cls := btnPrimary,
                  disabled <-- simRunning.signal,
                  child.text <-- simRunning.signal.map(running => if running then "Simulazione…" else "Simula"),
                  onClick --> (_ => runSimulation()),
                ),
              ),
              child <-- simResult.signal.map {
                case None => emptyNode
                case Some(Left(err)) => errorBanner(err)
                case Some(Right(response)) => simResultBanner(response)
              },
            )
        },
      )
    simulatorSection
  end apply
end PlanningSimulator
