package io.gitbub.nicolasfara.rstmanager.ui

import scala.annotation.targetName

import io.github.nicolasfara.rstmanager.api.list.SearchTerms

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.ui.Components.{ inputCls, nextDomId }
import org.scalajs.dom

/**
 * The searchable single-select ("combobox") of the forms, re-exported by [[Components]]: a text input filtering its options as the user types, with
 * keyboard navigation and an optional "create" entry.
 */
object Combobox:

  /** Case-insensitive substring match of the typed text on an (already lower-case) option label; blank text matches everything. */
  private val labelMatch: String => String => Boolean = typed =>
    val needle = typed.trim.nn.toLowerCase.nn
    lowered => needle.isEmpty || lowered.contains(needle)

  /**
   * Searchable single-select ("combobox"): a text input that filters `opts` in real time (case-insensitive substring match on the label); clicking a
   * result selects it. While not editing, the input shows the label of the selected value; blurring without picking anything discards the search text
   * and reverts to that label. At most `maxResults` matches are listed; beyond that, a footer invites the user to refine the search, so a large
   * option list never floods the dropdown.
   */
  def searchableSelect(
      valueSignal: Signal[String],
      writer: Observer[String],
      opts: Signal[List[(String, String)]],
      placeholderText: String,
      maxResults: Int,
  ): HtmlElement =
    combobox(
      valueSignal,
      writer,
      opts.map(_.map((id, labelText) => (id, labelText, labelText))),
      labelMatch,
      placeholderText,
      maxResults,
      emptyMod,
      None,
    )

  /**
   * Variant of [[searchableSelect]] whose `inputMods` are applied to the inner text `<input>` (the root is a wrapper `div`), so a [[FieldSpec]]
   * `bind` (id, ARIA, invalid style) reaches the focusable control.
   */
  def searchableSelect(
      valueSignal: Signal[String],
      writer: Observer[String],
      opts: Signal[List[(String, String)]],
      placeholderText: String,
      maxResults: Int,
      inputMods: Modifier[HtmlElement],
  ): HtmlElement =
    combobox(
      valueSignal,
      writer,
      opts.map(_.map((id, labelText) => (id, labelText, labelText))),
      labelMatch,
      placeholderText,
      maxResults,
      inputMods,
      None,
    )

  /**
   * Variant of [[searchableSelect]] whose options are `(value, label, searchText)`: the label is what is shown, the search text what the typed query
   * is matched against, term by term — every blank-separated term must appear in it, case-insensitively (see [[SearchTerms]]). So one option can be
   * found by any of the words or codes its search text gathers (e.g. a material by internal code, description, or any of its MPNs).
   */
  @targetName("searchableSelectWithSearchText")
  def searchableSelect(
      valueSignal: Signal[String],
      writer: Observer[String],
      opts: Signal[List[(String, String, String)]],
      placeholderText: String,
      maxResults: Int,
  ): HtmlElement =
    combobox(valueSignal, writer, opts, SearchTerms.haystackMatcher, placeholderText, maxResults, emptyMod, None)

  /** Variant of the search-text [[searchableSelect]] whose `inputMods` are applied to the inner text `<input>`. */
  @targetName("searchableSelectWithSearchTextAndInputMods")
  def searchableSelect(
      valueSignal: Signal[String],
      writer: Observer[String],
      opts: Signal[List[(String, String, String)]],
      placeholderText: String,
      maxResults: Int,
      inputMods: Modifier[HtmlElement],
  ): HtmlElement =
    combobox(valueSignal, writer, opts, SearchTerms.haystackMatcher, placeholderText, maxResults, inputMods, None)

  /**
   * The "create" entry of a creatable [[searchableSelect]]: always the last row of the open list, labelled `label(typed)` (the trimmed search text,
   * empty when nothing is typed). Picking it (click, or Enter while it is active) closes the list and calls `onCreate(typed)`, e.g. to open a
   * creation dialog prefilled with what the user was looking for.
   */
  final case class ComboboxCreate(label: String => String, onCreate: String => Unit)

  /**
   * Variant of [[searchableSelect]] (with `inputMods`) that also offers `create` as the last row of the list, so a value that is not there yet can be
   * created without leaving the form. When nothing matches the search, the create row is the active one: Enter creates.
   */
  def searchableSelect(
      valueSignal: Signal[String],
      writer: Observer[String],
      opts: Signal[List[(String, String)]],
      placeholderText: String,
      maxResults: Int,
      inputMods: Modifier[HtmlElement],
      create: ComboboxCreate,
  ): HtmlElement =
    combobox(
      valueSignal,
      writer,
      opts.map(_.map((id, labelText) => (id, labelText, labelText))),
      labelMatch,
      placeholderText,
      maxResults,
      inputMods,
      Some(create),
    )

  /**
   * The combobox behind both [[searchableSelect]] variants: `matches(typed)` tests the lower-case search text of each option (lowered once per load
   * of the options, and `typed` read once per keystroke) to decide which options are listed while typing. It follows the ARIA combobox pattern: the
   * list opens on click, on typing and on ArrowDown (not on focus, so a programmatic focus never covers the field's error); ArrowUp/ArrowDown move
   * the active option (`aria-activedescendant`, kept scrolled into view), Enter picks it, Escape closes the list.
   */
  private def combobox(
      valueSignal: Signal[String],
      writer: Observer[String],
      opts: Signal[List[(String, String, String)]],
      matches: String => String => Boolean,
      placeholderText: String,
      maxResults: Int,
      inputMods: Modifier[HtmlElement],
      create: Option[ComboboxCreate],
  ): HtmlElement =
    val listId = nextDomId("combobox-list")
    // The options with their search text in lower case, computed when the options change (not on every keystroke).
    val prepared: Signal[List[(String, String, String)]] = opts.map(_.map((id, labelText, searchText) => (id, labelText, searchText.toLowerCase.nn)))
    def optionId(index: Int): String = s"$listId-opt-$index"
    // `None` = not editing (show the selected label); `Some(text)` = the search text being typed.
    val query = Var(Option.empty[String])
    val open = Var(false)
    // Index of the highlighted option among the visible ones; -1 = none.
    val active = Var(-1)
    // Synchronous mirrors read by the keyboard handlers.
    val latestOpts = Var(List.empty[(String, String, String)])
    val latestValue = Var("")
    // Visible matches plus how many further matches were cut off by `maxResults`.
    def visibleOf(typed: Option[String], options: List[(String, String, String)]): (List[(String, String, String)], Int) =
      val matching = typed.fold(options) { text =>
        val test = matches(text)
        options.filter((_, _, searchText) => test(searchText))
      }
      (matching.take(maxResults), (matching.size - maxResults).max(0))
    def visibleNow(): List[(String, String, String)] = visibleOf(query.now(), latestOpts.now())._1
    // The create row (when offered) follows the visible options, at index `visible.size`.
    val createCount = if create.isDefined then 1 else 0
    def typedNow(): String = query.now().fold("")(_.trim.nn)
    val displayValue: Signal[String] =
      query.signal.combineWith(valueSignal, prepared).map { case (typed, selected, options) =>
        typed.getOrElse(options.collectFirst { case (id, labelText, _) if id == selected => labelText }.getOrElse(""))
      }
    val filtered: Signal[(List[(String, String, String)], Int)] = query.signal.combineWith(prepared).map(visibleOf)
    val activeDescendant: Signal[String] =
      open.signal.combineWith(active.signal, filtered).map { case (isOpen, index, (options, _)) =>
        if isOpen && index >= 0 && index < options.size then optionId(index) else ""
      }

    def scrollActiveIntoView(): Unit =
      (dom.document.getElementById(listId), dom.document.getElementById(optionId(active.now()))) match
        case (list: dom.HTMLElement, item: dom.HTMLElement) =>
          if item.offsetTop < list.scrollTop then list.scrollTop = item.offsetTop
          else if item.offsetTop + item.offsetHeight > list.scrollTop + list.clientHeight then
            list.scrollTop = item.offsetTop + item.offsetHeight - list.clientHeight
        case _ => ()
    def openList(): Unit =
      if !open.now() then
        val visible = visibleNow()
        // With nothing listed, the create row (if any) is the one Enter picks.
        active.set(if visible.isEmpty && create.isDefined then 0 else ComboboxNav.initial(visible.map(_._1), latestValue.now()))
        open.set(true)
        scrollActiveIntoView()
    def close(): Unit =
      open.set(false)
      query.set(None)
      active.set(-1)
    def moveActive(delta: Int): Unit =
      active.set(ComboboxNav.move(active.now(), delta, visibleNow().size + createCount))
      scrollActiveIntoView()
    def choose(id: String): Unit =
      writer.onNext(id)
      close()
    def chooseCreate(): Unit =
      create.foreach { action =>
        val typed = typedNow()
        close()
        action.onCreate(typed)
      }
    def onKey(event: dom.KeyboardEvent): Unit = event.key match
      case "ArrowDown" =>
        event.preventDefault()
        if !open.now() then openList() else if !event.altKey then moveActive(1)
      case "ArrowUp" =>
        if open.now() then
          event.preventDefault()
          moveActive(-1)
      case "Enter" =>
        if open.now() then
          val visible = visibleNow()
          val index = active.now()
          visible.lift(index) match
            case Some((id, _, _)) =>
              event.preventDefault()
              choose(id)
            case None if create.isDefined && index == visible.size =>
              event.preventDefault()
              chooseCreate()
            case None => ()
      case "Escape" =>
        // Consumed only while there is something to close, so a second Escape still reaches an enclosing dialog.
        if open.now() || query.now().isDefined then
          event.stopPropagation()
          close()
      case _ => ()

    div(
      cls := "relative",
      prepared --> latestOpts.writer,
      valueSignal --> latestValue.writer,
      input(
        typ := "text",
        cls := inputCls,
        placeholder := placeholderText,
        role := "combobox",
        aria.autoComplete := "list",
        aria.controls := listId,
        aria.expanded <-- open.signal,
        aria.activeDescendant <-- activeDescendant,
        autoComplete := "off",
        spellCheck := false,
        controlled(
          value <-- displayValue,
          onInput.mapToValue --> { text =>
            query.set(Some(text))
            active.set(0)
            open.set(true)
          },
        ),
        onClick --> (_ => openList()),
        // Selection happens on the options' mousedown, which fires before this blur.
        onBlur --> (_ => close()),
        onKeyDown --> (event => onKey(event)),
        inputMods,
      ),
      // The listbox is always in the DOM (hidden while closed), so the input's `aria-controls` always points to an existing element.
      div(
        idAttr := listId,
        role := "listbox",
        cls := "absolute z-50 mt-1 max-h-56 w-full overflow-y-auto rounded-md border border-slate-200 bg-white shadow-lg",
        cls <-- open.signal.map(isOpen => if isOpen then "" else "hidden"),
        children <-- open.signal.combineWith(filtered).map { case (isOpen, options, hiddenCount) =>
          // The create row: its label follows the typed text, so it is updated in place rather than rebuilt on every keystroke.
          val createRow = create.toList.map { action =>
            val index = options.size
            div(
              idAttr := optionId(index),
              role := "option",
              aria.selected := false,
              cls := "cursor-pointer border-t border-slate-100 px-2.5 py-2 text-sm font-medium text-sky-700",
              cls <-- active.signal.map(current => if current == index then "bg-sky-50" else ""),
              child.text <-- query.signal.map(typed => action.label(typed.fold("")(_.trim.nn))),
              onMouseEnter --> (_ => active.set(index)),
              onMouseDown.preventDefault --> (_ => chooseCreate()),
            )
          }
          if !isOpen then Nil
          else if options.isEmpty then div(cls := "px-2.5 py-2 text-sm text-slate-400", "Nessun risultato") :: createRow
          else
            options.zipWithIndex.map { case ((id, labelText, _), index) =>
              div(
                idAttr := optionId(index),
                role := "option",
                aria.selected <-- valueSignal.map(_ == id),
                cls := "cursor-pointer px-2.5 py-1.5 text-sm text-slate-700",
                cls <-- active.signal.map(current => if current == index then "bg-slate-100" else ""),
                cls <-- valueSignal.map(selected => if selected == id then "font-medium" else ""),
                labelText,
                onMouseEnter --> (_ => active.set(index)),
                // `mousedown` (not `click`) so it wins over the input's blur; preventDefault keeps the input focused.
                onMouseDown.preventDefault --> (_ => choose(id)),
              )
            } ++ Option
              .when(hiddenCount > 0)(
                div(
                  cls := "border-t border-slate-100 px-2.5 py-1.5 text-xs text-slate-400",
                  s"… e altri $hiddenCount risultati — continua a digitare per affinare la ricerca",
                ),
              )
              .toList ++ createRow
          end if
        },
      ),
    )
  end combobox
end Combobox

/**
 * Pure keyboard navigation of the combobox list ([[Components.searchableSelect]]): which option is active (highlighted) among `size` visible ones, as
 * an index where -1 means none.
 */
private[ui] object ComboboxNav:

  /** The active index after moving by `delta` from `current`, wrapping around; from none, down starts at the first and up at the last. */
  def move(current: Int, delta: Int, size: Int): Int =
    if size <= 0 then -1
    else if current < 0 || current >= size then (if delta >= 0 then 0 else size - 1)
    else Math.floorMod(current + delta, size)

  /** The option active when the list opens: the selected value if it is listed, else the first one; none when the list is empty. */
  def initial(ids: List[String], selected: String): Int =
    if ids.isEmpty then -1 else ids.indexOf(selected).max(0)
end ComboboxNav
