package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.util.Try

import io.gitbub.nicolasfara.rstmanager.ui.OrderEditDraft.*

/** The multiplier ×N of a saved manufacturing in the "Modifica ordine" draft ([[OrderEditDraft]]): its rescale, preview and provisional totals. */
object OrderEditRescale:

  /**
   * An amount `value` (whole minutes, or thousandths of a material unit) for `from` units rescaled to `to` units, exactly as the server does:
   * `value × to / from` rounded half up in integer arithmetic, at least 1 for a positive amount; a zero (or negative) amount is kept.
   */
  def rescaleUnits(value: Long, from: Int, to: Int): Long =
    if value <= 0 || from <= 0 then value
    else math.max(1L, (2L * value * to + from) / (2L * from))

  /** Planned minutes `minutes` for `from` units rescaled to `to` units ([[rescaleUnits]]). */
  def rescaledMinutes(minutes: Int, from: Int, to: Int): Int = rescaleUnits(minutes.toLong, from, to).toInt

  /** [[rescaleUnits]] for a material counted in whole units, on thousandths: rounded up to a whole unit (so at least 1 for a positive amount). */
  def rescaleWhole(thousandths: Long, from: Int, to: Int): Long =
    val rescaled = rescaleUnits(thousandths, from, to)
    if rescaled <= 0 then rescaled else (rescaled + 999) / 1000 * 1000

  /** Whether a material line is counted in whole units (pieces, packs): its rescale rounds up. An unknown or missing unit is fractional. */
  def isWholeUnit(unit: Option[String]): Boolean = unit.flatMap(WarehouseFormats.MeasureUnit.fromWire).exists(!_.allowsFractions)

  /**
   * Material quantity `quantity` (decimal text) for `from` units rescaled to `to` units, as the server does: on its thousandths, [[rescaleWhole]] for
   * a material counted in whole units (`wholeUnits`), [[rescaleUnits]] otherwise, back to a 3-decimal quantity; `None` when `quantity` is not a
   * decimal.
   */
  def rescaledQuantity(quantity: String, from: Int, to: Int, wholeUnits: Boolean): Option[String] =
    Try(BigDecimal(quantity.trim.nn).setScale(MaterialDrafts.quantityScale, BigDecimal.RoundingMode.HALF_UP)).toOption.map { value =>
      val thousandths = value.bigDecimal.unscaledValue.longValue
      val rescaled = if wholeUnits then rescaleWhole(thousandths, from, to) else rescaleUnits(thousandths, from, to)
      BigDecimal(rescaled, MaterialDrafts.quantityScale).bigDecimal.toPlainString
    }

  /**
   * The planned hours (`h:mm`) task `task` of manufacturing `row` will have before any hand edit: the server hours, rescaled while a new valid ×N is
   * unsaved.
   */
  def expectedBaseline(row: MfgRow, task: TaskRow): String =
    row.targetQuantity.fold(task.baseline.expected)(to => Formats.duration(rescaledMinutes(task.server.expectedMinutes, row.quantity, to)))

  /**
   * One value of the rescale preview: what (task name, material code), the saved value and the rescaled one, as display text; `typed` is the value
   * typed by hand, which is saved in place of the rescaled one.
   */
  final case class RescaleItem(label: String, before: String, after: String, typed: Option[String]) derives CanEqual

  /** A task (named `label`) whose hours already done exceed the planned hours it will have after the save, both `h:mm`. */
  final case class Overrun(label: String, done: String, planned: String) derives CanEqual

  /**
   * What a new ×N of a manufacturing changes on save: the planned hours of its tasks, the quantities of its material lines (none when
   * `materialsTyped`: the edited lines are sent as typed, without a rescale), and the open tasks whose hours done would exceed the new planned hours.
   */
  final case class RescalePreview(hours: List[RescaleItem], materials: List[RescaleItem], materialsTyped: Boolean, overruns: List[Overrun])
      derives CanEqual

  /** The preview of what a new ×N of `row` rescales on save, with tasks named by `taskName`; `None` while the ×N is unchanged or invalid. */
  def rescalePreview(row: MfgRow, taskName: UUID => String): Option[RescalePreview] =
    row.targetQuantity.map { to =>
      val from = row.quantity
      val hours = row.tasks.map { task =>
        val after = expectedBaseline(row, task)
        val typed = Option.when(task.expectedEdited && durationChanged(after, task.current.expected))(task.current.expected.trim.nn)
        RescaleItem(taskName(task.templateTaskId), Formats.duration(task.server.expectedMinutes), after, typed)
      }
      val materialsTyped = materialsChanged(row)
      val lines =
        if materialsTyped then Nil
        else
          row.server.materials.flatMap { line =>
            def text(value: String): String = line.unit.fold(WarehouseFormats.formatDecimal(value, 0, MaterialDrafts.quantityScale))(
              WarehouseFormats.formatQty(value, _),
            )
            rescaledQuantity(line.quantity, from, to, isWholeUnit(line.unit)).map(after =>
              RescaleItem(line.internalCode.getOrElse(Formats.shortId(line.materialId)), text(line.quantity), text(after), None),
            )
          }
      val overruns = row.tasks.filter(_.server.status != "completed").flatMap { task =>
        val planned = Formats.parseDuration(task.current.expected).getOrElse(Formats.parseDuration(expectedBaseline(row, task)).getOrElse(0))
        val done = Formats.parseDuration(task.current.completed).getOrElse(task.server.completedMinutes.getOrElse(0))
        Option.when(done > planned)(Overrun(taskName(task.templateTaskId), Formats.duration(done), Formats.duration(planned)))
      }
      RescalePreview(hours, lines, materialsTyped, overruns)
    }

  // ---- Provisional totals ------------------------------------------------------------------------

  /** The planned minutes of `row` after the save: the hours shown in its task fields (the saved ones where the text is unreadable). */
  def plannedMinutes(row: MfgRow): Int =
    row.tasks.map(task => Formats.parseDuration(task.current.expected).getOrElse(task.server.expectedMinutes)).sum

  private def decimal(text: String): Option[BigDecimal] = Try(BigDecimal(text.trim.nn)).toOption

  private def money(value: BigDecimal): String = value.setScale(2, BigDecimal.RoundingMode.HALF_UP).bigDecimal.toPlainString

  /**
   * The materials cost of `row` after a new ×N `to`: each saved line rescaled ([[rescaledQuantity]]) at its frozen price. The saved cost when the
   * lines were edited (sent as typed) or a value is unreadable.
   */
  private def rescaledCost(row: MfgRow, to: Int): BigDecimal =
    val saved = decimal(row.server.materialsCost).getOrElse(BigDecimal(0))
    if materialsChanged(row) then saved
    else
      val lines = row.server.materials.map { line =>
        for
          quantity <- rescaledQuantity(line.quantity, row.quantity, to, isWholeUnit(line.unit)).flatMap(decimal)
          price <- decimal(line.unitPrice)
        yield quantity * price
      }
      if lines.forall(_.isDefined) then lines.flatten.sum else saved

  /**
   * The totals of `row` as they will be after the save while a new ×N is unsaved (planned hours shown, materials rescaled), to show as provisional;
   * `None` while the ×N is unchanged or invalid.
   */
  def provisionalTotals(row: MfgRow): Option[OrderDrafts.MfgTotals] =
    row.targetQuantity.map(to => OrderDrafts.MfgTotals(row.tasks.size, plannedMinutes(row), money(rescaledCost(row, to))))

  /**
   * The order totals (planned minutes, materials cost) as they will be after the save while some ×N is unsaved: the rows with a new ×N count their
   * [[provisionalTotals]], the others their saved values. `None` while no ×N changed.
   */
  def provisionalOrderTotals(draft: Draft): Option[(Int, String)] =
    Option.when(draft.mfgs.exists(_.targetQuantity.isDefined)) {
      val minutes =
        draft.mfgs.map(row => if row.targetQuantity.isDefined then plannedMinutes(row) else row.server.tasks.map(_.expectedMinutes).sum).sum
      val delta =
        draft.mfgs.flatMap(row => row.targetQuantity.map(to => rescaledCost(row, to) - decimal(row.server.materialsCost).getOrElse(BigDecimal(0))))
      (minutes, money(decimal(draft.order.materialsCost).getOrElse(BigDecimal(0)) + delta.sum))
    }
end OrderEditRescale
