package io.gitbub.nicolasfara.rstmanager.ui

import io.gitbub.nicolasfara.rstmanager.api.Dtos.*

/**
 * Pure (DOM-free) derivations of the planning board ([[PlanningPage]]): the slices of the plan by day and by week, the urgency colour of a slice, the
 * diagnostics of the plan, the completed tasks that can be reactivated, and the phrasing of a delay.
 */
private[ui] object PlanningBoard:

  /** Visual treatment for a planned task slice based on how close its day is to the manufacturing deadline. */
  final case class Urgency(cardCls: String, label: String, labelCls: String) derives CanEqual

  /**
   * Maps the days between a slice's scheduled day and its manufacturing deadline to a colour scale: red = late, orange = due today, yellow = due
   * tomorrow, sky = due soon, blue = on time.
   */
  def urgencyFor(daysToDeadline: Option[Int]): Urgency = daysToDeadline match
    case Some(d) if d < 0 => Urgency("border-rose-300 border-l-rose-500 bg-rose-50", "In ritardo", "bg-rose-100 text-rose-700")
    case Some(0) => Urgency("border-orange-300 border-l-orange-500 bg-orange-50", "Scade oggi", "bg-orange-100 text-orange-700")
    case Some(1) => Urgency("border-amber-300 border-l-amber-500 bg-amber-50", "Scade domani", "bg-amber-100 text-amber-700")
    case Some(d) if d <= 3 => Urgency("border-sky-300 border-l-sky-500 bg-sky-50", s"Tra $d giorni", "bg-sky-100 text-sky-700")
    case Some(_) => Urgency("border-blue-300 border-l-blue-500 bg-blue-50", "In tempo", "bg-blue-100 text-blue-700")
    case None => Urgency("border-slate-200 border-l-slate-300 bg-white", "", "bg-slate-100 text-slate-600")

  /** Groups every slice of the attempt by day, whether the attempt is in progress or completed. */
  def slicesByDay(state: PlanningStateDto): List[(String, List[ScheduledTaskSliceDto])] =
    state.result match
      case Some(result) => result.schedules.sortBy(_.day).map(schedule => schedule.day -> schedule.slices)
      case None =>
        state.inProgress match
          case Some(inProgress) => inProgress.slices.groupBy(_.day).toList.sortBy(_._1)
          case None => Nil

  /**
   * The day columns of the plan: [[slicesByDay]] with each day normalized to a `YYYY-MM-DD` key (see [[Formats.dateKey]]), so that the week keys and
   * the week days align whatever the time component of the server's instants.
   */
  def dayColumns(state: PlanningStateDto): List[(String, List[ScheduledTaskSliceDto])] =
    slicesByDay(state).map((day, slices) => Formats.dateKey(day) -> slices)

  /** The Monday keys of the weeks the `days` (day keys of [[dayColumns]]) fall in, sorted and without repetitions. */
  def weeksOf(days: List[String]): List[String] = days.map(Formats.weekKey).distinct.sorted

  /**
   * The slices of one day, each with its occurrence among the identical ones before it (0 for the first): a key that is unique even if the plan lists
   * the same slice twice, so the day column can keep the card of each slice across refreshes and filters.
   */
  def withOccurrence(slices: List[ScheduledTaskSliceDto]): List[(ScheduledTaskSliceDto, Int)] =
    slices
      .foldLeft((List.empty[(ScheduledTaskSliceDto, Int)], Map.empty[ScheduledTaskSliceDto, Int])) { case ((acc, seen), slice) =>
        val occurrence = seen.getOrElse(slice, 0)
        ((slice, occurrence) :: acc, seen.updated(slice, occurrence + 1))
      }
      ._1
      .reverse

  /** The diagnostics of the plan, completed or in progress: delayed orders, delayed manufacturings, unplanned orders and warnings. */
  def diagnostics(
      state: PlanningStateDto,
  ): (List[DelayedOrderDto], List[DelayedManufacturingDto], List[UnplannedOrderDto], List[PlanningWarningDto]) =
    state.result
      .map(r => (r.delayedOrders, r.delayedManufacturings, r.unplannedOrders, r.warnings))
      .orElse(state.inProgress.map(ip => (ip.delayedOrders, ip.delayedManufacturings, ip.unplannedOrders, ip.warnings)))
      .getOrElse((Nil, Nil, Nil, Nil))

  /** A completed scheduled task flattened with its order/manufacturing context, for the completed-tasks section. */
  final case class CompletedRow(order: OrderResponse, manufacturing: ManufacturingResponse, task: ScheduledTaskDto)

  /** Completed tasks across all non-cancelled orders, most recently completed first. */
  def completedRows(orders: List[OrderResponse]): List[CompletedRow] =
    val rows =
      for
        order <- orders if order.status != "cancelled"
        manufacturing <- order.manufacturings
        task <- manufacturing.tasks if task.status == "completed"
      yield CompletedRow(order, manufacturing, task)
    rows.sortBy(_.task.completionDate.getOrElse(""))(using Ordering[String].reverse)

  /** Human phrasing for how much a manufacturing's completion date slips between two ISO instants. */
  def delayAmount(fromIso: String, toIso: String): String =
    Formats.daysUntil(fromIso, toIso) match
      case Some(1) => "Slitta di 1 giorno"
      case Some(days) if days > 1 => s"Slitta di $days giorni"
      case Some(0) => "Data invariata"
      case Some(days) => s"Anticipa di ${math.abs(days)} giorni"
      case None => "Date da verificare"
end PlanningBoard
