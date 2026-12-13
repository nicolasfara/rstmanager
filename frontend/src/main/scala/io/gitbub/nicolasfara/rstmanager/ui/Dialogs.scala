package io.gitbub.nicolasfara.rstmanager.ui

import com.raquo.laminar.api.L.*
import com.raquo.laminar.codecs.StringAsIsCodec
import io.gitbub.nicolasfara.rstmanager.ui.Components.{ btnDangerSolid, btnGhost, btnPrimary, card, nextDomId }
import org.scalajs.dom

/**
 * The modal dialogs of the pages, re-exported by [[Components]]: the "are you sure?" confirmation and the small form dialog, with their focus
 * handling.
 */
object Dialogs:

  /** `aria-modal`, which Laminar does not predefine. */
  private val ariaModal: HtmlAttr[String] = htmlAttr("aria-modal", StringAsIsCodec)

  /** Elements that take the keyboard focus inside a dialog. */
  private val focusableSelector =
    "a[href], button:not([disabled]), input:not([disabled]), select:not([disabled]), textarea:not([disabled]), [tabindex]:not([tabindex='-1'])"

  /** The rendered (not `hidden`) focusable elements inside `root`, in document order. */
  private def focusablesIn(root: dom.Element): List[dom.HTMLElement] =
    val nodes = root.querySelectorAll(focusableSelector)
    (0 until nodes.length).toList.flatMap { index =>
      nodes(index) match
        case element: dom.HTMLElement if element.getClientRects().length > 0 => Some(element)
        case _ => None
    }

  /** Keeps Tab / Shift+Tab cycling among the focusable elements of `root` (a dialog), so the focus never reaches the page underneath. */
  private def trapTab(root: dom.Element, event: dom.KeyboardEvent): Unit =
    // Handled by the innermost dialog only (a dialog may sit inside another one's content).
    event.stopPropagation()
    val items = focusablesIn(root)
    val current = dom.document.activeElement
    (items.headOption, items.lastOption) match
      case (Some(first), Some(last)) =>
        val outside = !root.contains(current)
        if event.shiftKey && (outside || (current eq first)) then
          event.preventDefault()
          last.focus()
        else if !event.shiftKey && (outside || (current eq last)) then
          event.preventDefault()
          first.focus()
      case _ => event.preventDefault()

  /**
   * Focus handling of a dialog shown while `isOpen`: on opening it remembers the focused element and, on the next frame (once the dialog is
   * displayed), focuses `initial()`; on closing it gives the focus back to the remembered element if it is still in the page.
   */
  private def dialogFocus(isOpen: Signal[Boolean], initial: () => Option[dom.HTMLElement]): Modifier[HtmlElement] =
    var wasOpen = false
    var previous = Option.empty[dom.HTMLElement]
    isOpen --> { open =>
      if open && !wasOpen then
        previous = dom.document.activeElement match
          case element: dom.HTMLElement => Some(element)
          case _ => None
        val _ = dom.window.requestAnimationFrame(_ => initial().foreach(_.focus()))
      else if !open && wasOpen then
        previous.filter(element => dom.document.body.contains(element)).foreach(_.focus())
        previous = None
      wasOpen = open
    }

  /** Visual tone of a [[confirmDialog]]: destructive actions get a warning look, everything else a neutral one. */
  enum DialogTone derives CanEqual:
    case Danger, Neutral

  /**
   * A compact, centered confirmation dialog — the house style for "are you sure?" prompts across the app. Shows a tonal icon, a title and message,
   * and a Cancel/Confirm pair (stacked on mobile, inline on desktop). Clicking the backdrop cancels. Drive `isOpen`/`titleText`/`message` from the
   * caller's state (typically a `Var[Option[T]]`); `onCancel`/`onConfirm` should also flip that state closed.
   *
   * It is an ARIA `alertdialog`: on opening the focus moves to the safest choice ("Annulla" for a [[DialogTone.Danger]] dialog, otherwise the first
   * field of `body` or the confirm button), Tab cycles inside the dialog, Escape cancels, and on closing the focus returns where it was.
   */
  def confirmDialog(
      isOpen: Signal[Boolean],
      titleText: Signal[String],
      message: Signal[String],
      confirmLabel: String,
      tone: DialogTone,
      onCancel: () => Unit,
      onConfirm: () => Unit,
  ): HtmlElement =
    confirmDialog(isOpen, titleText, message, confirmLabel, tone, emptyNode, Signal.fromValue(true), onCancel, onConfirm)

  /**
   * Variant of [[confirmDialog]] with extra `body` content under the message (e.g. a required "reason" input, carrying its own top margin); the
   * confirm button stays disabled while `confirmEnabled` is false.
   */
  def confirmDialog(
      isOpen: Signal[Boolean],
      titleText: Signal[String],
      message: Signal[String],
      confirmLabel: String,
      tone: DialogTone,
      body: Modifier[HtmlElement],
      confirmEnabled: Signal[Boolean],
      onCancel: () => Unit,
      onConfirm: () => Unit,
  ): HtmlElement =
    confirmDialog(isOpen, titleText, message, Signal.fromValue(confirmLabel), "Annulla", tone, body, confirmEnabled, onCancel, onConfirm)

  /** Variant of [[confirmDialog]] with a custom cancel label (e.g. "Continua a modificare" when discarding a draft). */
  def confirmDialog(
      isOpen: Signal[Boolean],
      titleText: Signal[String],
      message: Signal[String],
      confirmLabel: String,
      cancelLabel: String,
      tone: DialogTone,
      onCancel: () => Unit,
      onConfirm: () => Unit,
  ): HtmlElement =
    confirmDialog(
      isOpen,
      titleText,
      message,
      Signal.fromValue(confirmLabel),
      cancelLabel,
      tone,
      emptyNode,
      Signal.fromValue(true),
      onCancel,
      onConfirm,
    )

  /** Variant of [[confirmDialog]] whose confirm label follows the pending action (e.g. "Completa 3 task"). */
  def confirmDialog(
      isOpen: Signal[Boolean],
      titleText: Signal[String],
      message: Signal[String],
      confirmLabel: Signal[String],
      tone: DialogTone,
      onCancel: () => Unit,
      onConfirm: () => Unit,
  ): HtmlElement =
    confirmDialog(isOpen, titleText, message, confirmLabel, "Annulla", tone, emptyNode, Signal.fromValue(true), onCancel, onConfirm)

  private def confirmDialog(
      isOpen: Signal[Boolean],
      titleText: Signal[String],
      message: Signal[String],
      confirmLabel: Signal[String],
      cancelLabel: String,
      tone: DialogTone,
      body: Modifier[HtmlElement],
      confirmEnabled: Signal[Boolean],
      onCancel: () => Unit,
      onConfirm: () => Unit,
  ): HtmlElement =
    val (iconWrapCls, iconChar, confirmCls) = tone match
      case DialogTone.Danger => ("bg-rose-100 text-rose-600", "⚠", btnDangerSolid)
      case DialogTone.Neutral => ("bg-sky-100 text-sky-600", "?", s"$btnPrimary justify-center")
    val titleId = nextDomId("dialog-title")
    val messageId = nextDomId("dialog-message")
    val cancelButton = button(tpe := "button", cls := s"$btnGhost flex-1 justify-center", cancelLabel, onClick --> (_ => onCancel()))
    val confirmButton =
      button(
        tpe := "button",
        cls := s"$confirmCls flex-1",
        child.text <-- confirmLabel,
        disabled <-- confirmEnabled.map(!_),
        onClick --> (_ => onConfirm()),
      )
    val bodyBox = div(body)
    val dialogCard = card(
      cls := "p-6",
      role := "alertdialog",
      ariaModal := "true",
      aria.labelledBy := titleId,
      aria.describedBy := messageId,
      onClick.stopPropagation --> (_ => ()),
      div(
        cls := "flex flex-col items-center gap-4 text-center",
        div(
          aria.hidden := true,
          cls := s"flex h-12 w-12 items-center justify-center rounded-full $iconWrapCls",
          span(cls := "text-2xl leading-none", iconChar),
        ),
        div(
          cls := "space-y-1",
          h2(idAttr := titleId, cls := "text-base font-semibold text-slate-900", child.text <-- titleText),
          p(idAttr := messageId, cls := "text-sm text-slate-500", child.text <-- message),
        ),
      ),
      bodyBox,
      div(cls := "mt-6 flex flex-col-reverse gap-2 sm:flex-row", cancelButton, confirmButton),
    )
    def initialFocus(): Option[dom.HTMLElement] = tone match
      case DialogTone.Danger => Some(cancelButton.ref)
      case DialogTone.Neutral => focusablesIn(bodyBox.ref).headOption.orElse(focusablesIn(dialogCard.ref).lastOption)
    div(
      cls := "fixed inset-0 z-50 items-center justify-center overflow-y-auto bg-slate-900/50 p-4",
      cls <-- isOpen.map(open => if open then "flex" else "hidden"),
      // Clicking the backdrop (but not the card) cancels.
      onClick --> (_ => onCancel()),
      onKeyDown --> { event =>
        event.key match
          case "Escape" =>
            event.stopPropagation()
            onCancel()
          case "Tab" => trapTab(dialogCard.ref, event)
          case _ => ()
      },
      dialogFocus(isOpen, () => initialFocus()),
      div(cls := "w-full max-w-sm", dialogCard),
    )
  end confirmDialog

  /**
   * A modal dialog holding a small form (e.g. creating a customer without leaving the order page): a header with `titleText`, `description` (empty =
   * none) and a close button, a scrollable `body`, and the `footer` (the form's actions) always visible under it. Nearly full-screen on a phone.
   *
   * It is an ARIA `dialog`: on opening the focus moves to the first field of `body`, Tab cycles inside the dialog, Escape and the close button call
   * `onCancel`, and on closing the focus returns where it was. Clicking the backdrop does nothing, so a misplaced click never loses what was typed.
   */
  def formDialog(isOpen: Signal[Boolean], titleText: String, description: String, onCancel: () => Unit)(
      body: Modifier[HtmlElement],
      footer: Modifier[HtmlElement],
  ): HtmlElement =
    val titleId = nextDomId("dialog-title")
    val bodyBox = div(cls := "min-h-0 flex-1 overflow-y-auto px-4 py-4 sm:px-6", body)
    val dialogCard = div(
      cls := "flex max-h-[calc(100dvh-1rem)] w-full max-w-2xl flex-col rounded-xl border border-slate-200 bg-white shadow-xl sm:max-h-[90vh]",
      role := "dialog",
      ariaModal := "true",
      aria.labelledBy := titleId,
      div(
        cls := "flex items-start gap-3 border-b border-slate-100 px-4 py-3 sm:px-6",
        div(
          cls := "min-w-0 flex-1",
          h2(idAttr := titleId, cls := "text-base font-semibold text-slate-900", titleText),
          if description.isEmpty then emptyNode else p(cls := "mt-0.5 text-xs text-slate-500", description),
        ),
        button(
          tpe := "button",
          cls := "-mr-1 flex h-9 w-9 shrink-0 items-center justify-center rounded-md text-slate-500 hover:bg-slate-100 hover:text-slate-800",
          aria.label := "Chiudi",
          span(aria.hidden := true, cls := "text-lg leading-none", "✕"),
          onClick --> (_ => onCancel()),
        ),
      ),
      bodyBox,
      div(cls := "border-t border-slate-100 px-4 py-3 sm:px-6", footer),
    )
    div(
      cls := "fixed inset-0 z-50 items-center justify-center bg-slate-900/50 p-2 sm:p-4",
      cls <-- isOpen.map(open => if open then "flex" else "hidden"),
      onKeyDown --> { event =>
        event.key match
          case "Escape" =>
            event.stopPropagation()
            onCancel()
          case "Tab" => trapTab(dialogCard.ref, event)
          case _ => ()
      },
      dialogFocus(isOpen, () => focusablesIn(bodyBox.ref).headOption),
      dialogCard,
    )
  end formDialog
end Dialogs
