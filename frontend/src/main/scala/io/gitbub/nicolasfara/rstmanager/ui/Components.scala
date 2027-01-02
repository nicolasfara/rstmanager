package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.annotation.targetName
import scala.concurrent.ExecutionContext.Implicits.global
import scala.concurrent.Future

import io.github.nicolasfara.rstmanager.api.Dtos.ApiError
import io.github.nicolasfara.rstmanager.api.list.SearchTerms

import com.raquo.airstream.web.DomEventStream
import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.api.ApiClient
import io.gitbub.nicolasfara.rstmanager.auth.{ AuthService, Role }
import org.scalajs.dom

/**
 * Minimal, reusable Tailwind-styled building blocks shared by all pages. The combobox ([[Combobox]]), the dialogs ([[Dialogs]]) and the form page
 * layout ([[FormLayout]]) live in their own files and are re-exported here, so `import Components.*` reaches all of them.
 */
object Components:
  export Combobox.*
  export Dialogs.*
  export FormLayout.*

  // ---- Class tokens ------------------------------------------------------------------------------

  val btnPrimary =
    "inline-flex items-center gap-1.5 rounded-md bg-slate-900 px-3 py-1.5 text-sm font-medium text-white hover:bg-slate-700 disabled:opacity-50"
  val btnGhost =
    "inline-flex items-center gap-1.5 rounded-md border border-slate-300 px-3 py-1.5 text-sm font-medium text-slate-700 hover:bg-slate-100"
  val btnSmall = "inline-flex items-center rounded-md border border-slate-300 px-2 py-1 text-xs font-medium text-slate-600 hover:bg-slate-100"
  val btnDanger = "inline-flex items-center rounded-md border border-rose-300 px-2 py-1 text-xs font-medium text-rose-700 hover:bg-rose-50"

  /**
   * Action bar at the bottom of a mobile list card: its buttons (direct children, [[roleGated]] ones included) get a 40px touch target. The cards
   * only show below the breakpoint where their list switches to a table, so the desktop buttons keep their compact size.
   */
  val cardActionsCls = "flex flex-wrap gap-2 border-t border-slate-100 pt-3 *:min-h-10"

  /** Grows the buttons directly inside a group always on screen (e.g. a card row's actions) to a 40px touch target below `md`. */
  val touchChildrenCls = "*:min-h-10 md:*:min-h-0"

  val btnDangerSolid =
    "inline-flex items-center justify-center gap-1.5 rounded-md bg-rose-600 px-3 py-1.5 text-sm font-medium text-white hover:bg-rose-500 disabled:opacity-50"
  private[ui] val inputCls =
    "w-full rounded-md border border-slate-300 px-2.5 py-1.5 text-sm text-slate-800 focus:border-slate-500 focus:outline-none focus:ring-1 focus:ring-slate-500"
  private val labelCls = "mb-1 block text-xs font-medium text-slate-500"

  /** Small uppercase heading of a form block (e.g. "Lavorazioni", "Materiali"). */
  val subheadingCls = "text-xs font-semibold uppercase tracking-wide text-slate-500"

  /** Extra classes of a control whose value is invalid; `!` so they win over the neutral border/ring of the input. */
  val inputInvalidCls = "border-rose-400! focus:border-rose-500! focus:ring-rose-500!"

  /** A text-only button (secondary inline actions such as "↺ Usa proposta" or "← Torna agli ordini"). */
  val btnLink =
    "inline-flex items-center gap-1 rounded-sm text-sm font-medium text-slate-600 underline-offset-2 hover:text-slate-900 hover:underline"

  // ---- Layout primitives -------------------------------------------------------------------------

  def card(mods: Modifier[HtmlElement]*): HtmlElement =
    div(cls := "rounded-xl border border-slate-200 bg-white shadow-sm", mods)

  /** Renders `el` only while the logged-in user satisfies `required`. UI gating is cosmetic: the server enforces authorization. */
  def roleGated(required: Role)(el: => HtmlElement): Modifier[HtmlElement] =
    child.maybe <-- AuthService.hasRoleSignal(required).map(allowed => Option.when(allowed)(el))

  def sectionTitle(text: String): HtmlElement =
    h2(cls := "text-base font-semibold text-slate-800", text)

  def field(labelText: String, control: HtmlElement): HtmlElement =
    label(cls := "block", span(cls := labelCls, labelText), control)

  /** A read-only labelled value (the fields of a mobile list card, of a details panel): small grey label over the value. */
  def readField(labelText: String, valueNode: Modifier[HtmlElement]): HtmlElement =
    div(
      cls := "min-w-0 space-y-0.5",
      div(cls := "text-xs font-medium text-slate-500", labelText),
      div(cls := "break-words text-sm text-slate-800", valueNode),
    )

  // ---- Form controls -----------------------------------------------------------------------------

  def textInput(state: Var[String]): HtmlElement =
    textInput(state, "", "text")

  def textInput(state: Var[String], placeholderText: String): HtmlElement =
    textInput(state, placeholderText, "text")

  def textInput(state: Var[String], placeholderText: String, inputType: String): HtmlElement =
    input(
      typ := inputType,
      cls := inputCls,
      placeholder := placeholderText,
      controlled(value <-- state.signal, onInput.mapToValue --> state),
    )

  /** Variant of [[textInput]] that accepts a `Signal` for reading and an `Observer` for writing. */
  def textInput(valueSignal: Signal[String], writer: Observer[String], placeholderText: String, inputType: String): HtmlElement =
    input(
      typ := inputType,
      cls := inputCls,
      placeholder := placeholderText,
      controlled(value <-- valueSignal, onInput.mapToValue --> writer),
    )

  def textInput(valueSignal: Signal[String], writer: Observer[String], placeholderText: String): HtmlElement =
    textInput(valueSignal, writer, placeholderText, "text")

  /** Variant of [[textInput]] rendered as a multi-line textarea. */
  def textAreaInput(valueSignal: Signal[String], writer: Observer[String], placeholderText: String): HtmlElement =
    textArea(
      cls := inputCls,
      placeholder := placeholderText,
      rows := 3,
      controlled(value <-- valueSignal, onInput.mapToValue --> writer),
    )

  def selectInput(state: Var[String], opts: Signal[List[(String, String)]]): HtmlElement =
    selectInput(state.signal, state.writer, opts)

  /**
   * Variant of [[selectInput]] that accepts a `Signal` for reading and an `Observer` for writing. The `<option>`s are bound before the controlled
   * value, and the value is re-applied whenever the options change: a browser drops a `select` value that matches no option yet, so a select mounted
   * with a value (or whose options load after it) would otherwise show its first option instead of the bound value.
   */
  def selectInput(valueSignal: Signal[String], writer: Observer[String], opts: Signal[List[(String, String)]]): HtmlElement =
    select(
      cls := inputCls,
      children <-- opts.map(_.map { case (optValue, optLabel) => option(value := optValue, optLabel) }),
      controlled(value <-- valueSignal.combineWith(opts).map((selected, _) => selected), onChange.mapToValue --> writer),
    )

  /** Sequence behind the DOM ids that shared components generate for ARIA references (listbox, dialog title). */
  private var domIdSeq = 0

  private[ui] def nextDomId(prefix: String): String =
    domIdSeq += 1
    s"$prefix-$domIdSeq"

  /** A select over a fixed list of `(value, label)` options, read through `valueSignal` and written through `writer`. */
  def staticSelect(valueSignal: Signal[String], writer: Observer[String], opts: List[(String, String)]): HtmlElement =
    selectInput(valueSignal, writer, Signal.fromValue(opts))

  // ---- Validation --------------------------------------------------------------------------------

  /** Combines a dynamic list of signals into one signal of their values; an empty list gives a constant empty list (`combineSeq` alone would not). */
  def combineAll[A](signals: List[Signal[A]]): Signal[List[A]] =
    if signals.isEmpty then Signal.fromValue(List.empty[A]) else Signal.combineSeq(signals).map(_.toList)

  /**
   * The inline error under a control, with DOM id `id` (the target of the control's `aria-describedby`): a polite live region showing `error`, empty
   * while there is none.
   */
  def fieldError(id: String, error: Signal[Option[String]]): HtmlElement =
    div(
      idAttr := id,
      aria.live := "polite",
      cls <-- error.map(current => if current.isDefined then "mt-1 text-xs font-medium text-rose-600" else ""),
      child.text <-- error.map(_.getOrElse("")),
    )

  /** The legend of a form with required fields: "I campi con * sono obbligatori.", the `*` styled like the fields' required markers. */
  def requiredLegend: HtmlElement =
    p(
      cls := "text-xs text-slate-500",
      "I campi con ",
      span(aria.hidden := true, cls := "text-rose-600", "*"),
      span(cls := "sr-only", "asterisco"),
      " sono obbligatori.",
    )

  // ---- Form building blocks ----------------------------------------------------------------------

  /** Small uppercase heading of a block inside a form (see [[subheadingCls]]). */
  def subheading(text: String): HtmlElement = div(cls := subheadingCls, text)

  /** Muted helper text shown under a control. */
  def hint(text: String): HtmlElement = div(cls := "mt-1 text-xs text-slate-400", text)

  private def errorListElement(errors: List[String]): HtmlElement =
    ul(cls := "mt-3 list-disc pl-5 text-xs text-rose-600", errors.map(error => li(error)))

  /** The validation messages as a red bullet list; nothing while there are none. */
  def errorList(errors: Signal[List[String]]): Modifier[HtmlElement] =
    child.maybe <-- errors.map(list => Option.when(list.nonEmpty)(errorListElement(list)))

  /** Variant of [[errorList]] for messages already resolved (e.g. inside a `child <--` mapping). */
  def errorList(errors: List[String]): Modifier[HtmlElement] =
    if errors.isEmpty then emptyNode else errorListElement(errors)

  /**
   * What [[field]] needs to render an accessible, validated form field: the visible label, the DOM `id` of the control (also the anchor that
   * [[FormFocus.focus]] targets), the required marker, an optional hint, the inline error to show (usually from [[FormTouch.visible]]), and extra
   * modifiers for the wrapper (e.g. the `focusout` touch tracking added by [[FormTouch.spec]], or a dynamic warning under the control).
   */
  final case class FieldSpec(
      labelText: String,
      id: String,
      required: Boolean = false,
      hintText: Option[String] = None,
      error: Signal[Option[String]] = Signal.fromValue(None),
      wrapperMods: Modifier[HtmlElement] = emptyMod,
  ):
    def hintId: String = s"$id-hint"
    def errorId: String = s"$id-error"

  private def requiredMarker(required: Boolean): Modifier[HtmlElement] =
    if required then List(span(aria.hidden := true, cls := "ml-0.5 text-rose-600", "*"), span(cls := "sr-only", " (obbligatorio)"))
    else emptyMod

  /**
   * A labelled field driven by `spec`: `<label for=id>` with the required `*` (hidden from screen readers, which read "(obbligatorio)" instead), the
   * hint and the inline error (a polite live region). `control` receives the `bind` modifier to apply to the actual focusable control: it sets `id`,
   * `aria-required`, `aria-invalid`, `aria-describedby` (hint and error) and the invalid style. For a [[searchableSelect]] pass `bind` as its
   * `inputMods`.
   */
  def field(spec: FieldSpec)(control: Modifier[HtmlElement] => HtmlElement): HtmlElement =
    val invalid = spec.error.map(_.isDefined)
    val bind: Modifier[HtmlElement] = List(
      idAttr := spec.id,
      aria.required := spec.required,
      aria.invalid <-- invalid.map(isInvalid => if isInvalid then "true" else "false"),
      aria.describedBy <-- invalid.map(isInvalid =>
        (spec.hintText.map(_ => spec.hintId).toList ++ Option.when(isInvalid)(spec.errorId)).mkString(" "),
      ),
      cls <-- invalid.map(isInvalid => if isInvalid then inputInvalidCls else ""),
    )
    div(
      cls := "block",
      spec.wrapperMods,
      label(forId := spec.id, cls := labelCls, spec.labelText, requiredMarker(spec.required)),
      control(bind),
      spec.hintText.fold[Modifier[HtmlElement]](emptyNode)(text => div(idAttr := spec.hintId, cls := "mt-1 text-xs text-slate-400", text)),
      fieldError(spec.errorId, spec.error),
    )
  end field

  /** Segmented single choice (a few mutually exclusive options, e.g. priority): `opts` are `(value, label)` pairs. */
  def segmented(valueSignal: Signal[String], writer: Observer[String], opts: List[(String, String)]): HtmlElement =
    segmented(valueSignal, writer, opts, emptyMod)

  /**
   * Variant of [[segmented]] with `groupMods` on the `radiogroup` element (e.g. a [[FieldSpec]] `bind`, or `aria.label`). Each option is a `button`
   * with `role=radio` and `aria-checked`, following the ARIA radio group pattern: the group is a single Tab stop (the checked option, or the first
   * when none is), Left/Up and Right/Down select the previous/next option (wrapping), Home/End the first/last, and the focus follows the selection.
   * The options stay mounted when the value changes, so a caller rebuilding other content on a switch keeps the focus here. When the group itself
   * gets the focus (e.g. a page or [[FormFocus.focus]] focusing its DOM id), it hands it to the checked option, so the arrow keys work at once.
   * Options are 40px tall below `md` (touch target).
   */
  def segmented(valueSignal: Signal[String], writer: Observer[String], opts: List[(String, String)], groupMods: Modifier[HtmlElement]): HtmlElement =
    val values = opts.map(_._1)
    val tabStop = valueSignal.map(RadioGroupNav.tabStop(values, _))
    val options = opts.zipWithIndex.map { case ((optValue, optLabel), index) =>
      val active = valueSignal.map(_ == optValue)
      button(
        tpe := "button",
        role := "radio",
        aria.checked <-- active.map(isActive => if isActive then "true" else "false"),
        tabIndex <-- tabStop.map(stop => if stop == index then 0 else -1),
        cls := "min-h-10 rounded px-3 py-1 text-sm font-medium transition-colors md:min-h-0",
        cls := "focus:outline-none focus-visible:ring-2 focus-visible:ring-slate-500",
        cls <-- active.map(isActive => if isActive then "bg-slate-900 text-white shadow-sm" else "text-slate-600 hover:bg-slate-200"),
        optLabel,
        onClick --> (_ => writer.onNext(optValue)),
      )
    }
    options.zipWithIndex.foreach { (option, index) =>
      option.amend(
        onKeyDown --> { event =>
          RadioGroupNav.target(event.key, index, options.size).foreach { next =>
            event.preventDefault()
            writer.onNext(values(next))
            options(next).ref.focus()
          }
        },
      )
    }
    div(
      role := "radiogroup",
      cls := "inline-flex flex-wrap gap-1 rounded-md border border-slate-300 bg-slate-50 p-0.5",
      groupMods,
      inContext { group =>
        onFocus --> { event =>
          if event.target.eq(group.ref) then
            group.ref.querySelector("[aria-checked='true']") match
              case option: dom.HTMLElement => option.focus()
              case _ => ()
        }
      },
      options,
    )
  end segmented

  /** Completion state of a [[formSection]]: no indicator, all good, or `count` things still to fix. */
  enum SectionStatus derives CanEqual:
    case Neutral
    case Complete
    case Pending(count: Int)

  /** "✓" when `errorCount` is 0, else "⚠ n" (amber), with screen-reader text. */
  def statusIcon(errorCount: Int): HtmlElement =
    if errorCount <= 0 then
      span(
        cls := "inline-flex items-center gap-1 text-xs font-medium text-emerald-700",
        span(aria.hidden := true, "✓"),
        span(cls := "sr-only", "Completo"),
      )
    else
      span(
        cls := "inline-flex items-center gap-1 rounded-full bg-amber-50 px-2 py-0.5 text-xs font-medium text-amber-700",
        span(aria.hidden := true, s"⚠ $errorCount"),
        span(cls := "sr-only", if errorCount == 1 then "1 elemento da completare" else s"$errorCount elementi da completare"),
      )

  private def sectionHeading(title: String, description: String): HtmlElement =
    div(
      cls := "min-w-0 flex-1",
      h2(cls := "text-base font-semibold text-slate-800", title),
      if description.isEmpty then emptyNode else p(cls := "mt-0.5 text-xs text-slate-500", description),
    )

  /**
   * A numbered form section card: number badge, title, description (empty = none) and the `status` indicator; `content` goes in the body (so an
   * `idAttr` among it anchors the body).
   */
  def formSection(number: Int, title: String, description: String, status: Signal[SectionStatus])(content: Modifier[HtmlElement]*): HtmlElement =
    sectionTag(
      cls := "rounded-xl border border-slate-200 bg-white shadow-sm",
      div(
        cls := "flex items-start gap-3 border-b border-slate-100 px-4 py-3",
        span(
          aria.hidden := true,
          cls := "flex h-7 w-7 shrink-0 items-center justify-center rounded-full text-sm font-semibold",
          cls <-- status.map {
            case SectionStatus.Complete => "bg-emerald-100 text-emerald-700"
            case _ => "bg-slate-100 text-slate-700"
          },
          number.toString,
        ),
        sectionHeading(title, description),
        child <-- status.map {
          case SectionStatus.Neutral => emptyNode
          case SectionStatus.Complete => statusIcon(0)
          case SectionStatus.Pending(count) => statusIcon(count)
        },
      ),
      div(cls := "scroll-mt-20 space-y-4 p-4", content),
    )

  /** Variant of [[formSection]] without number and status. */
  def formSection(title: String, description: String)(content: Modifier[HtmlElement]*): HtmlElement =
    sectionTag(
      cls := "rounded-xl border border-slate-200 bg-white shadow-sm",
      div(cls := "flex items-start gap-3 border-b border-slate-100 px-4 py-3", sectionHeading(title, description)),
      div(cls := "scroll-mt-20 space-y-4 p-4", content),
    )

  /** A group of related fields inside a form, as a `<fieldset>` with its `<legend>` styled as a [[subheading]]. */
  def fieldGroup(legendText: String)(content: Modifier[HtmlElement]*): HtmlElement =
    fieldSet(
      cls := "min-w-0 space-y-3",
      legend(cls := s"$subheadingCls mb-2", legendText),
      content,
    )

  /**
   * Checkbox chips for a multiple choice (e.g. "Dipende da"): `choices` are `(id, label)` pairs, `selected` drives the checked state and
   * `toggle(id, checked)` runs on every change. Hidden while `choices` is empty. The chips are rebuilt only when the choices really change (not on
   * every emission of a draft they derive from), so a chip just toggled from the keyboard keeps the focus.
   */
  def checkboxChips(
      labelText: String,
      choices: Signal[List[(String, String)]],
      selected: Signal[Set[String]],
      toggle: (String, Boolean) => Unit,
  ): HtmlElement =
    div(
      child <-- choices.distinct.map { list =>
        if list.isEmpty then emptyNode
        else
          div(
            role := "group",
            aria.label := labelText,
            cls := "mt-2 flex flex-wrap items-center gap-2 text-xs text-slate-600",
            span(aria.hidden := true, cls := "font-medium text-slate-500", labelText),
            list.map { case (id, choiceLabel) =>
              label(
                cls := "inline-flex items-center gap-1 rounded-md border border-slate-200 px-2 py-1",
                input(
                  typ := "checkbox",
                  checked <-- selected.map(_.contains(id)),
                  onChange.mapToChecked --> { isChecked => toggle(id, isChecked) },
                ),
                choiceLabel,
              )
            },
          )
      },
    )

  /**
   * A collapsible card. The header is a toggle `button` (`aria-expanded`, `aria-controls=panelId`) showing `summary`; `actions` sit next to it,
   * outside the button (no nested buttons). The `body` is always mounted and only hidden while collapsed, so its state (comboboxes, loaded materials)
   * survives collapsing. `hasIssues` gives the card an amber border.
   */
  def accordionCard(
      panelId: String,
      expanded: Signal[Boolean],
      onToggle: () => Unit,
      summary: Modifier[HtmlElement],
      actions: Modifier[HtmlElement],
      hasIssues: Signal[Boolean],
  )(body: Modifier[HtmlElement]*): HtmlElement =
    div(
      cls := "rounded-lg border bg-white",
      cls <-- hasIssues.map(issues => if issues then "border-amber-300" else "border-slate-200"),
      div(
        cls := "flex items-center gap-2 px-3 py-2",
        button(
          tpe := "button",
          cls := "flex min-w-0 flex-1 items-center gap-2 rounded-md py-1 text-left focus:outline-none focus-visible:ring-2 focus-visible:ring-slate-500",
          aria.expanded <-- expanded,
          aria.controls := panelId,
          span(
            aria.hidden := true,
            cls := "shrink-0 text-xs text-slate-400 transition-transform",
            cls <-- expanded.map(open => if open then "rotate-90" else ""),
            "▶",
          ),
          div(cls := "min-w-0 flex-1", summary),
          onClick --> (_ => onToggle()),
        ),
        div(cls := "flex shrink-0 items-center gap-2", actions),
      ),
      div(
        idAttr := panelId,
        cls := "border-t border-slate-100 p-3",
        cls <-- expanded.map(open => if open then "" else "hidden"),
        body,
      ),
    )

  /** Neutral information box (slate), e.g. the read-only reason under a [[formPage]] title. */
  def infoNote(text: String): HtmlElement =
    div(role := "note", cls := "rounded-md border border-slate-200 bg-slate-50 p-3 text-sm text-slate-700", text)

  /** Warning variant of [[infoNote]] (amber), e.g. "the record no longer exists", "completed manufacturing: stock unload updated". */
  def warningNote(text: String): HtmlElement =
    div(role := "note", cls := "rounded-md border border-amber-200 bg-amber-50 p-3 text-sm text-amber-800", text)

  // ---- Feedback ----------------------------------------------------------------------------------

  def badge(text: String, colorClasses: String): HtmlElement =
    span(cls := s"inline-flex items-center rounded-full border px-2 py-0.5 text-xs font-medium $colorClasses", text)

  def statusBadge(status: String): HtmlElement =
    val color = status match
      case "completed" => "bg-emerald-50 text-emerald-700 border-emerald-200"
      case "in_progress" => "bg-sky-50 text-sky-700 border-sky-200"
      case "delivered" => "bg-violet-50 text-violet-700 border-violet-200"
      case "suspended" | "paused" => "bg-amber-50 text-amber-700 border-amber-200"
      case "rejected" | "cancelled" => "bg-rose-50 text-rose-700 border-rose-200"
      case _ => "bg-slate-50 text-slate-600 border-slate-200"
    badge(OrderStatus.label(status).replace('_', ' ').nn, color)

  /** The share (0..100) of `done` over `total` minutes; 0 when `total` is not positive. */
  def progressPercent(done: Int, total: Int): Int = if total > 0 then math.min(100, math.max(0, done * 100 / total)) else 0

  /**
   * A thin progress bar of `(done, total)` minutes, green once the total is covered, followed by "done/total h" (`h:mm`, "—" while unknown) titled
   * `labelTitle`. `trackCls` is the background of the empty track, chosen for the surface it sits on.
   */
  def progressBar(progress: Signal[Option[(Int, Int)]], trackCls: String, labelTitle: String): HtmlElement =
    val percent = progress.map(_.fold(0)(progressPercent))
    div(
      cls := "flex items-center gap-2",
      div(
        cls := s"h-1.5 min-w-0 flex-1 overflow-hidden rounded-full $trackCls",
        aria.hidden := true,
        div(
          cls := "h-full rounded-full transition-all",
          cls <-- percent.map(p => if p >= 100 then "bg-emerald-500" else "bg-slate-500/70"),
          width <-- percent.map(p => s"$p%"),
        ),
      ),
      span(
        cls := "shrink-0 text-[11px] tabular-nums text-slate-500",
        title := labelTitle,
        child.text <-- progress.map {
          case Some((done, total)) => s"${Formats.duration(done)}/${Formats.duration(total)}h"
          case None => "—"
        },
      ),
    )
  end progressBar

  /** Whether the viewport matches the media `query` (e.g. `(min-width: 768px)`, Tailwind's `md`), live as the window is resized. */
  def mediaMatches(query: String): Signal[Boolean] =
    val list = dom.window.matchMedia(query)
    DomEventStream[dom.Event](list, "change").map(_ => list.matches).startWith(list.matches)

  /** True from Tailwind's `md` breakpoint up: where a list shows its table instead of the stacked cards. */
  def isDesktopSignal: Signal[Boolean] = mediaMatches("(min-width: 768px)")

  def spinner: HtmlElement =
    div(cls := "flex items-center gap-2 p-6 text-sm text-slate-400", "Caricamento…")

  def emptyState(text: String): HtmlElement =
    div(cls := "rounded-lg border border-dashed border-slate-200 p-6 text-center text-sm text-slate-400", text)

  def errorBanner(err: ApiError): HtmlElement =
    div(
      cls := "rounded-md border border-rose-200 bg-rose-50 p-3 text-sm text-rose-700",
      div(cls := "font-medium", err.message),
      if err.details.nonEmpty then ul(cls := "mt-1 list-disc pl-5 text-xs", err.details.map(d => li(d)))
      else emptyNode,
    )

  /**
   * Variant of [[errorBanner]] with a "Chiudi" button, for page-level messages not tied to a form (e.g. a refused delete over a list). An ARIA
   * `alert`; `onDismiss` should clear the caller's state. Give it an `idAttr` (via `amend`) to move the focus to it with [[FormFocus.focus]].
   */
  def errorBanner(err: ApiError, onDismiss: () => Unit): HtmlElement =
    div(
      role := "alert",
      cls := "flex items-start gap-3 rounded-md border border-rose-200 bg-rose-50 p-3 text-sm text-rose-700",
      div(
        cls := "min-w-0 flex-1",
        div(cls := "font-medium", err.message),
        if err.details.nonEmpty then ul(cls := "mt-1 list-disc pl-5 text-xs", err.details.map(d => li(d))) else emptyNode,
      ),
      button(
        tpe := "button",
        cls := "inline-flex min-h-10 shrink-0 items-center rounded-md border border-rose-300 px-2 py-1 text-xs font-medium text-rose-700 hover:bg-rose-100 md:min-h-0",
        "Chiudi",
        onClick --> (_ => onDismiss()),
      ),
    )

  def showError(target: Var[Option[ApiError]], context: String)(err: ApiError): Unit =
    ErrorCenter.reportTo(target, context)(err)

  /**
   * Variant of [[showError]] for a refused list action (e.g. a delete) whose banner over the list is the only feedback: logged, without the global
   * toast, so the user does not see the same error twice.
   */
  def showBannerError(target: Var[Option[ApiError]], context: String)(err: ApiError): Unit =
    ErrorCenter.logTo(target, context)(err)

  /** Renders a possibly-loading, possibly-failed remote resource. */
  def renderResult[A](signal: Signal[Option[ApiClient.Result[A]]])(render: A => HtmlElement): HtmlElement =
    div(
      child <-- signal.map {
        case None => spinner
        case Some(Left(err)) => errorBanner(err)
        case Some(Right(data)) => render(data)
      },
    )

  // ---- Data loading ------------------------------------------------------------------------------

  /**
   * Turns a `tick` signal + a loading effect into a resource signal that reloads on every tick.
   *
   * Reloads happen **in place**: the previously loaded value stays visible while the new request is in flight (no spinner/empty flash), and
   * consecutive identical results don't re-render (`distinct`). This keeps refreshes — including the automatic ones — visually smooth.
   */
  def loadable[A](tick: Signal[Any])(load: () => Future[ApiClient.Result[A]]): Signal[Option[ApiClient.Result[A]]] =
    loadableBy(tick)(_ => load())

  /**
   * Variant of [[loadable]] for a list paged by the server: loads again on every `tick` and whenever `request` (page, search, sort, filters) changes.
   * The changes of `request` are debounced, so typing in the search box sends one request, and so does a filter that also goes back to the first
   * page. The answer of a superseded request is dropped.
   */
  def pagedLoadable[Q, A](tick: Signal[Any], request: Signal[Q])(load: Q => Future[ApiClient.Result[A]]): Signal[Option[ApiClient.Result[A]]] =
    loadableBy(tick.combineWithFn(request.composeChanges(_.debounce(requestDebounceMs)))((_, asked) => asked))(load)

  private val requestDebounceMs = 200

  private def loadableBy[Q, A](input: Signal[Q])(load: Q => Future[ApiClient.Result[A]]): Signal[Option[ApiClient.Result[A]]] =
    input
      .flatMapSwitch(asked =>
        EventStream.fromFuture(
          load(asked).map {
            case Left(err) =>
              ErrorCenter.report("Caricamento dati", err)
              Left(err)
            case result => result
          },
        ),
      )
      .toWeakSignal
      .distinct

  extension [A](resource: Signal[Option[ApiClient.Result[A]]])
    /** The loaded value of `resource` through `f`, or `default` while it is loading or after a failure. */
    def loadedOr[B](default: B)(f: A => B): Signal[B] =
      resource.map {
        case Some(Right(value)) => f(value)
        case _ => default
      }

    /**
     * True while the last load of `resource`, one record read by its id, answered that the record does not exist (see [[DraftGuard.trackGone]]). Any
     * other failure says nothing about the record.
     */
    def notFound: Signal[Boolean] =
      resource.map {
        case Some(Left(error)) => error.code == "not-found"
        case _ => false
      }

  /**
   * True once the record `editingId` no longer exists, never for a new one (`None`): what an edit page gives to [[DraftGuard.trackGone]]. The record
   * is read by id on every `tick`, because the list behind the page holds one page of the records.
   */
  def deletedMeanwhile[A](tick: Signal[Any], editingId: Option[UUID])(load: UUID => Future[ApiClient.Result[A]]): Signal[Boolean] =
    editingId.fold(Signal.fromValue(false))(id => loadable(tick)(() => load(id)).notFound)

  // ---- Lists -------------------------------------------------------------------------------------

  /**
   * A list paged by the server: the rows of the loaded page through `render`, or why there are none (`empty` when the list itself is, `noMatch` under
   * a search or a filter), followed by the pager. The pager sits outside the rows, which are rebuilt on every load, so the arrow just used keeps the
   * keyboard focus.
   */
  def pagedRows[A](data: Signal[Option[ApiClient.Result[ShownPage[A]]]], pager: Pagination, empty: String, noMatch: String)(
      render: List[A] => HtmlElement,
  ): HtmlElement =
    div(
      renderResult(data) { shown =>
        if shown.page.items.nonEmpty then render(shown.page.items)
        else div(cls := "p-4", emptyState(if shown.filtered then noMatch else empty))
      },
      pager.controls(data.loadedOr(Paging.slice(List.empty[A], 0, Paging.defaultPageSize))(shown => Paging.of(shown.page))),
    )

  /** The search field of a list, searched by the server or on screen: typing updates `query` and brings `pager` back to the first page. */
  def searchBox(query: Var[String], placeholderText: String, pager: Pagination): HtmlElement =
    textInput(query.signal, Observer[String] { text => query.set(text); pager.reset() }, placeholderText, "search")

  /**
   * A loaded list searched and paginated on screen (`all` is a signal so that a [[TableSort]] can reorder it): keeps the rows of `all` whose `fields`
   * match `query` term by term (see [[SearchTerms]]), renders the current page with `render` and the pager below it; `noMatch` is shown when the
   * query matches nothing.
   */
  def searchedPages[A](all: Signal[List[A]], query: Signal[String], fields: A => List[String], pager: Pagination, noMatch: String)(
      render: List[A] => HtmlElement,
  ): HtmlElement =
    searchedPages(all, query, Signal.fromValue(fields), pager, noMatch)(render)

  /**
   * Variant of [[searchedPages]] whose search fields depend on other loaded data (e.g. the name of a referenced customer). The text each row is
   * searched in is built when the rows or the fields change, so a keystroke only matches the typed terms against it (see [[SearchTerms.haystack]]).
   */
  @targetName("searchedPagesWithFieldsSignal")
  def searchedPages[A](all: Signal[List[A]], query: Signal[String], fields: Signal[A => List[String]], pager: Pagination, noMatch: String)(
      render: List[A] => HtmlElement,
  ): HtmlElement =
    val indexed = all.combineWith(fields).map((rows, fieldsOf) => rows.map(row => row -> SearchTerms.haystack(fieldsOf(row))))
    val matching = indexed.combineWith(query).map { (rows, typed) =>
      val matches = SearchTerms.haystackMatcher(typed)
      rows.collect { case (row, text) if matches(text) => row }
    }
    pager.view(matching)(shown => if shown.isEmpty then div(cls := "p-4", emptyState(noMatch)) else render(shown))

end Components

/**
 * Pure keyboard navigation of a radio group ([[Components.segmented]]), over `size` options by index: the single Tab stop and the option an arrow,
 * Home, or End key moves to.
 */
private[ui] object RadioGroupNav:

  /** The option index after `key` from `current`: Left/Up and Right/Down step (wrapping), Home/End jump; `None` for any other key. */
  def target(key: String, current: Int, size: Int): Option[Int] =
    val next = key match
      case "ArrowRight" | "ArrowDown" => Some(ComboboxNav.move(current, 1, size))
      case "ArrowLeft" | "ArrowUp" => Some(ComboboxNav.move(current, -1, size))
      case "Home" => Some(if size > 0 then 0 else -1)
      case "End" => Some(size - 1)
      case _ => None
    next.filter(_ >= 0)

  /** The option reachable with Tab: the checked one, else the first; -1 when there are no options. */
  def tabStop(values: List[String], selected: String): Int = ComboboxNav.initial(values, selected)
end RadioGroupNav
