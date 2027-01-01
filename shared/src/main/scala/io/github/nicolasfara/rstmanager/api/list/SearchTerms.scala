package io.github.nicolasfara.rstmanager.api.list

/**
 * Pure multi-term text search of the lists, the same on the server (the `q` parameter of a paged list) and in the SPA (the searchable selects and the
 * lists still filtered on screen): the query is split at blanks, and a text matches when every term appears in it, case-insensitively. A blank query
 * matches everything.
 *
 * A list filtered on every keystroke splits the query once ([[matcher]], [[haystackMatcher]]) instead of once per row, and can build the text of each
 * row once per load ([[haystack]]) instead of lowering its fields on every keystroke.
 */
object SearchTerms:

  /** The lower-case, non-empty terms of `query` (`" Tes  BLU "` → `List("tes", "blu")`). */
  def terms(query: String): List[String] =
    LowerCase(query.trim.nn).split("\\s+").nn.toList.map(_.nn).filter(_.nonEmpty)

  /** [[matchesAny]] with `query` split once: the test of the fields of one row. A blank query matches every row without reading its fields. */
  def matcher(query: String): List[String] => Boolean =
    val wanted = terms(query)
    if wanted.isEmpty then _ => true
    else
      fields =>
        val lowered = fields.map(LowerCase(_))
        wanted.forall(term => lowered.exists(_.contains(term)))

  /**
   * The lower-case text a row is searched in: its `fields` joined by line breaks. A term never holds a blank, so it never spans two fields: matching
   * the terms against this text ([[haystackMatcher]]) is the same as [[matchesAny]] on the fields.
   */
  def haystack(fields: List[String]): String = LowerCase(fields.mkString("\n"))

  /** The test of `query` against a [[haystack]], with `query` split once; a blank query matches everything. */
  def haystackMatcher(query: String): String => Boolean =
    val wanted = terms(query)
    if wanted.isEmpty then _ => true else text => wanted.forall(text.contains)

  /** True when every term of `query` appears in at least one of `fields` (case-insensitive). */
  def matchesAny(query: String, fields: List[String]): Boolean = matcher(query)(fields)

  /** True when every term of `query` appears in `text` (case-insensitive). */
  def matches(query: String, text: String): Boolean = matchesAny(query, List(text))
end SearchTerms
