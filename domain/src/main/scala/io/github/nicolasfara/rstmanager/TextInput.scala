package io.github.nicolasfara.rstmanager

/**
 * Normalization of raw text input, shared by the smart constructors that build domain values from commands and requests.
 *
 * It is never applied when decoding persisted events: their codecs refine the stored strings as they are, so a value stored before the input was
 * normalized still reads back unchanged.
 */
private[rstmanager] object TextInput:
  /** `raw` without surrounding blanks. */
  def trimmed(raw: String): String = raw.trim.nn

  /** An optional value without surrounding blanks; a blank one becomes absent. */
  def normalized(raw: Option[String]): Option[String] = raw.map(trimmed).filter(_.nonEmpty)
