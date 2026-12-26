package io.gitbub.nicolasfara.rstmanager.ui

/** Pure (DOM-free) handling of the free text typed in the forms, shared by the request builders. */
object FormText:

  /** The text of an optional field as the API takes it: trimmed, and absent when blank (`"  Note "` → `Some("Note")`, `"  "` → `None`). */
  def optional(text: String): Option[String] = Some(text.trim.nn).filter(_.nonEmpty)
