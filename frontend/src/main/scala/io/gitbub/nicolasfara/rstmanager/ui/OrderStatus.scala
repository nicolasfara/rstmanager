package io.gitbub.nicolasfara.rstmanager.ui

/** Shared vocabulary for order and manufacturing lifecycle statuses: human-readable labels, the editability rule and the order transitions. */
object OrderStatus:

  /** Only in-progress and suspended orders accept data/task edits (see the domain `Order` aggregate). */
  def isEditable(status: String): Boolean = status == "in_progress" || status == "suspended"

  /** Maps a backend status value to its Italian label; unknown values pass through unchanged. */
  def label(status: String): String = status match
    case "pending" => "In attesa"
    case "in_progress" => "In corso"
    case "suspended" => "Sospeso"
    case "completed" => "Completato"
    case "delivered" => "Consegnato"
    case "cancelled" => "Annullato"
    case "not_started" => "Non iniziata"
    case "paused" => "In pausa"
    case other => other

  /** The lifecycle actions offered on an order in `status`, as `(action, button label)` in button order ("cancel" excluded: it is a delete). */
  def transitions(status: String): List[(String, String)] = status match
    case "in_progress" => List("suspend" -> "Sospendi", "complete" -> "Completa")
    case "suspended" => List("reactivate" -> "Riattiva", "complete" -> "Completa")
    case "completed" => List("deliver" -> "Consegna", "reopen" -> "Riapri")
    case "cancelled" => List("reopen" -> "Riapri")
    case _ => Nil

  /**
   * The `(title, message)` of the acknowledgement asked before `action` on the order numbered `number`: completing, delivering and cancelling change
   * its lifecycle for good (or until it is reopened); `None` for an action that runs at once.
   */
  def confirmation(action: String, number: String): Option[(String, String)] = action match
    case "complete" =>
      Some(
        "Completare l'ordine?" ->
          s"Stai per segnare l'ordine $number come completato: le lavorazioni e i task ancora aperti verranno completati. Se riapri l'ordine torneranno allo stato attuale.",
      )
    case "deliver" => Some("Confermare la consegna?" -> s"Stai per segnare l'ordine $number come consegnato. L'operazione è definitiva.")
    case "cancel" =>
      Some(
        "Annullare l'ordine?" ->
          s"Stai per annullare l'ordine $number: verrà tolto dalla pianificazione. Potrai riaprirlo in seguito con \"Riapri\".",
      )
    case _ => None
end OrderStatus
