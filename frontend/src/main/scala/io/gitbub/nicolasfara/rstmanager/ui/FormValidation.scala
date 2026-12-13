package io.gitbub.nicolasfara.rstmanager.ui

/**
 * Pure, field-addressed validation results shared by the forms. A form defines its own `enum Field derives CanEqual` and returns
 * `List[FieldIssue[Field]]`; the page derives the inline error of each field with [[messageFor]] and the flat list (banners, existing specs) with
 * [[messages]].
 */
object FormValidation:

  /** One validation problem of `field`, with its Italian message. */
  final case class FieldIssue[F](field: F, message: String) derives CanEqual

  /**
   * Every problem of a form computed once: the `issues` in display order (full messages, e.g. with the row position) and the short `inline` message
   * shown under each field (the first one reported for it). A page with many fields derives each field's error from one shared [[Checked]] instead of
   * validating the whole form once per field.
   */
  final case class Checked[F](issues: List[FieldIssue[F]], inline: Map[F, String]) derives CanEqual

  object Checked:
    /** The [[Checked]] of `problems`, each issue paired with its inline text, in display order. */
    def of[F](problems: List[(FieldIssue[F], String)]): Checked[F] =
      // Reversed, so the first problem of a field is the last one written and wins.
      Checked(problems.map(_._1), problems.reverseIterator.map((issue, text) => issue.field -> text).toMap)

  extension [F](issues: List[FieldIssue[F]])
    /** The first message reported for `field`, if any. */
    def messageFor(field: F)(using CanEqual[F, F]): Option[String] = issues.collectFirst { case issue if issue.field == field => issue.message }

    /** Every message, in order. */
    def messages: List[String] = issues.map(_.message)
end FormValidation
