package io.github.nicolasfara.rstmanager.api.list

/**
 * Lower-casing that gives the same result on the server and in the browser. `String.toLowerCase` follows the default locale of the JVM (in a Turkish
 * one `"I"` does not become `"i"`), and Scala.js has no `java.util.Locale` to ask for the root one; `Char.toLower` never depends on the locale.
 */
private[list] object LowerCase:
  def apply(text: String): String = text.map(_.toLower)
