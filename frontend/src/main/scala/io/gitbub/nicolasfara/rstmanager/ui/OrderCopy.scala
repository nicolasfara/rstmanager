package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.*

import io.gitbub.nicolasfara.rstmanager.Equality.given
import io.gitbub.nicolasfara.rstmanager.ui.OrderDrafts.{ HeaderState, MfgCoreState, MfgSnapshot, TaskState }

/**
 * Pure, DOM-free start of a new order copied from an existing one ("Duplica"). The copy keeps the customer, priority, description, manufacturings,
 * tasks, employees, dependencies and materials; it drops what belongs to the original order only: number, dates, statuses, worked hours and the
 * frozen material prices (the current ones apply, as in any new order).
 */
private[ui] object OrderCopy:

  /** A material line left out of the copy, because the server accepts only active materials in a new order. */
  final case class OmittedMaterial(manufacturing: String, material: String) derives CanEqual

  /** The form state a copy starts from. */
  final case class Draft(header: HeaderState, manufacturings: List[MfgSnapshot], omitted: List[OmittedMaterial])

  /** The header of the copy, created `today`: delivery and work deadline are left for the user to fill in. */
  def headerOf(order: OrderResponse, today: String): HeaderState =
    HeaderState
      .initial(today)
      .copy(customerId = order.customerId.toString, priority = order.priority, description = order.description.getOrElse(""))

  /**
   * The copy of `order`. A manufacturing still identical to its template in `catalogs` is copied as a catalog one (so it keeps following ×N); any
   * other one, edited after it was added or no longer in the catalog, as a custom one with the tasks and hours it has in the order.
   */
  def of(order: OrderResponse, today: String, catalogs: List[ManufacturingCatalogResponse], newKey: () => Int): Draft =
    val keyed = order.manufacturings.map(m => m -> newKey())
    val keyById = keyed.map((m, key) => m.id -> key.toString).toMap
    val manufacturings = keyed.map { (m, key) =>
      val dependsOn = order.dependencies.filter(_.manufacturingId == m.id).flatMap(_.dependsOn).flatMap(keyById.get).toSet - key.toString
      manufacturingOf(m, key, dependsOn, catalogs, newKey)
    }
    val omitted = order.manufacturings.flatMap { m =>
      m.materials.filterNot(isAvailable).map(line => OmittedMaterial(m.code, line.internalCode.getOrElse(Formats.shortId(line.materialId))))
    }
    Draft(headerOf(order, today), manufacturings, omitted)

  /** Whether the hours of a copied custom task were typed by hand, i.e. differ from its task-catalog duration × `times`: they then ignore ×N. */
  def durationEdited(task: TaskState, times: Int, catalogMinutes: Option[Int]): Boolean =
    !catalogMinutes.map(_ * times).exists(minutes => Formats.parseDuration(task.hours).contains(minutes))

  private def isAvailable(line: MaterialLineResponse): Boolean = !line.archived && line.internalCode.isDefined

  private def optionalId(id: Option[UUID]): String = id.fold("")(_.toString)

  /** The edges of a task graph as `(task, prerequisite)` pairs, however they are grouped. */
  private def edges(pairs: List[(UUID, List[UUID])]): Set[(String, String)] =
    pairs.flatMap((task, dependsOn) => dependsOn.map(other => task.toString -> other.toString)).toSet

  private def matches(m: ManufacturingResponse, template: ManufacturingCatalogResponse): Boolean =
    def text(value: Option[String]): String = value.fold("")(_.trim.nn)
    val templateTasks = OrderDrafts.catalogMinutes(template).map((task, minutes) => task.id.toString -> minutes * m.quantity)
    template.code == m.code &&
    text(template.description) == text(m.description) &&
    templateTasks.sorted == m.tasks.map(t => t.taskId.toString -> t.expectedMinutes).sorted &&
    edges(template.dependencies.map(d => d.taskId -> d.dependsOn)) == edges(m.dependencies.map(d => d.taskId -> d.dependsOn))

  private def manufacturingOf(
      m: ManufacturingResponse,
      key: Int,
      dependsOn: Set[String],
      catalogs: List[ManufacturingCatalogResponse],
      newKey: () => Int,
  ): MfgSnapshot =
    val rows = MaterialDrafts.rowsOf(m.materials.filter(isAvailable), newKey)
    val employee = optionalId(m.preferredEmployeeId)
    catalogs.find(matches(m, _)) match
      case Some(template) =>
        val taskEmployees = m.tasks.flatMap(t => t.preferredEmployeeId.map(id => t.taskId.toString -> id.toString)).toMap
        val core = MfgCoreState("catalog", template.id.toString, "", "", "", employee, dependsOn, taskEmployees, m.quantity.toString)
        MfgSnapshot(key, core, Nil, rows.map(followTemplate(_, template, m.quantity)))
      case None =>
        val core = MfgCoreState("custom", "", m.code, "", m.description.getOrElse(""), employee, dependsOn, Map.empty, m.quantity.toString)
        val tasks = m.tasks.map { t =>
          val prerequisites = m.dependencies.filter(_.taskId == t.taskId).flatMap(_.dependsOn).map(_.toString).toSet
          TaskState(t.taskId.toString, Formats.duration(t.expectedMinutes), prerequisites, optionalId(t.preferredEmployeeId))
        }
        MfgSnapshot(key, core, tasks, rows)
  end manufacturingOf

  /** A line whose quantity is still the per-unit one of the template × `times` keeps following the multiplier. */
  private def followTemplate(row: MaterialDrafts.Row, template: ManufacturingCatalogResponse, times: Int): MaterialDrafts.Row =
    template.materials
      .find(_.materialId.toString == row.materialId)
      .map(line => MaterialDrafts.scaledRow(row.key, row.materialId, line.quantity, times))
      .filter(_.quantity == row.quantity)
      .getOrElse(row)

  /** The note about the materials left out; `None` when every line was copied. */
  def omittedText(omitted: List[OmittedMaterial]): Option[String] =
    Option.when(omitted.nonEmpty) {
      val lines = omitted.map(line => s"${line.material} (${line.manufacturing})").mkString(", ")
      s"Materiali non copiati perché archiviati o non più in magazzino: $lines."
    }
end OrderCopy
