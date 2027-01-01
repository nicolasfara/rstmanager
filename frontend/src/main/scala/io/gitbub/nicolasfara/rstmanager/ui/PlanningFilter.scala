package io.gitbub.nicolasfara.rstmanager.ui

import io.github.nicolasfara.rstmanager.api.list.SearchTerms

/**
 * Filters of the planning board: by assigned employee, catalog task and manufacturing template (by code), plus a free-text `query`. Each select value
 * is the value of its control; an empty value (or a blank query) matches any slice, and the filters combine in AND. The query is matched term by term
 * against the slice's search texts (see [[SearchTerms.matchesAny]]).
 */
final case class PlanningFilter(employeeId: String, taskId: String, manufacturingCode: String, query: String) derives CanEqual:

  def isEmpty: Boolean = employeeId.isEmpty && taskId.isEmpty && manufacturingCode.isEmpty && SearchTerms.terms(query).isEmpty

  def matches(keys: PlanningFilter.Keys): Boolean = matcher(keys)

  /** [[matches]] with the query split once, for testing every slice of the plan. */
  def matcher: PlanningFilter.Keys => Boolean =
    val text = SearchTerms.matcher(query)
    keys =>
      (employeeId.isEmpty || employeeId == keys.employeeId) &&
        (taskId.isEmpty || taskId == keys.taskId) &&
        (manufacturingCode.isEmpty || manufacturingCode == keys.manufacturingCode) &&
        text(keys.searchText)

object PlanningFilter:

  val empty: PlanningFilter = PlanningFilter("", "", "", "")

  /**
   * What a planned slice is filtered on, resolved from its scheduled ids (empty when not resolvable yet): the select keys and the texts the free-text
   * query is matched against (order number, customer, manufacturing code and description, task and employee names).
   */
  final case class Keys(employeeId: String, taskId: String, manufacturingCode: String, searchText: List[String])

  /**
   * Select options for one filter: "any" first, then the distinct `values` found in the plan sorted by label. A `selected` value that is no longer in
   * the plan stays listed, so the control keeps showing the active filter instead of silently falling back to "any".
   */
  def options(anyLabel: String, values: List[String], selected: String, label: String => String): List[(String, String)] =
    val listed = (if selected.isEmpty then values else selected :: values).filter(_.nonEmpty).distinct
    ("" -> anyLabel) :: listed.map(value => value -> label(value)).sortBy(_._2.toLowerCase.nn)
end PlanningFilter
