package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.util.Try

import io.gitbub.nicolasfara.rstmanager.Equality.given
import io.gitbub.nicolasfara.rstmanager.api.Dtos.*
import io.gitbub.nicolasfara.rstmanager.ui.OrderDrafts.{ TaskField, TaskState }

/**
 * Pure (DOM-free) state of the "Modifica ordine" page: the value edits of a saved order (header, manufacturings, scheduled tasks, materials) held as
 * a draft next to the server values they started from.
 *
 * Every row keeps its `baseline` (the server values) and its `current` (what the user typed). A field is a change while the two differ; [[changes]]
 * lists them, [[issues]] the ones that cannot be sent, and [[effects]] the requests that save them, as data executed by the view. After any server
 * response the draft is [[rebase]]d onto the new snapshot: the edits survive, the untouched fields take the server values, so a structural operation
 * (add or remove a manufacturing or a task) never loses the unsaved edits.
 *
 * The multiplier ×N of a saved manufacturing is an editable value like the others. Its task durations and material quantities are the totals for the
 * N units: a new ×N makes the server rescale them proportionally ([[rescaledMinutes]], [[rescaledQuantity]]), so while it is unsaved the planned
 * hours not typed by hand show the rescaled values, and the save sends only the hours typed by hand, as absolute values after the new ×N.
 */
object OrderEditDraft:

  // ---- State -------------------------------------------------------------------------------------

  /**
   * The editable order fields (`OrderUpdateRequest`). `deadline` is the work deadline and `delivery` the customer delivery, both as `yyyy-MM-dd`
   * date-input text.
   */
  final case class HeaderValues(priority: String, deadline: String, description: String, delivery: String) derives CanEqual

  /**
   * The editable fields of a saved manufacturing. `dependsOn` holds the ids (as text) of the other manufacturings of the order; `quantity` is the
   * typed multiplier ×N.
   */
  final case class MfgValues(description: String, deadline: String, status: String, employeeId: String, dependsOn: Set[String], quantity: String)
      derives CanEqual

  /** The editable fields of a scheduled task: durations as `h:mm` text, `dependsOn` the template-task ids (as text) of the same manufacturing. */
  final case class TaskValues(expected: String, completed: String, employeeId: String, dependsOn: Set[String]) derives CanEqual

  /**
   * A scheduled task as last received (`server`) with its baseline and the user's values. `expectedEdited` is set once the planned hours are typed by
   * hand ([[updateTask]]): from then on they no longer follow a new ×N, even when typed equal to the rescaled value, until the server confirms them.
   */
  final case class TaskRow(server: ScheduledTaskDto, baseline: TaskValues, current: TaskValues, expectedEdited: Boolean = false):
    def id: UUID = server.id
    def templateTaskId: UUID = server.taskId

  /** A saved manufacturing as last received (`server`), its values, its task rows and its material lines (baseline and current). */
  final case class MfgRow(
      server: ManufacturingResponse,
      baseline: MfgValues,
      current: MfgValues,
      tasks: List[TaskRow],
      baseMaterials: List[MaterialDrafts.Row],
      materials: List[MaterialDrafts.Row],
  ):
    def id: UUID = server.id
    def code: String = server.code

    /** The saved multiplier ×N of the manufacturing. */
    def quantity: Int = server.quantity

    /** The new multiplier ×N typed by the user: a valid one other than the saved one; `None` otherwise (blank, invalid or unchanged). */
    def targetQuantity: Option[Int] = OrderDrafts.parseQuantity(current.quantity).filter(_ != server.quantity)

    /** The multiplier ×N shown on the card: the new one while it is valid, the saved one otherwise. */
    def shownQuantity: Int = targetQuantity.getOrElse(quantity)

    /** Whether the manufacturing still needs its materials from the stock: a completed one has already unloaded them. */
    def needsStock: Boolean = server.status != "completed"
  end MfgRow

  /**
   * The whole draft: the last order snapshot received, the header values, and one row per manufacturing in the server order. `deadlineAnchor` is the
   * customer delivery the work deadline is aligned with while it follows the delivery ([[setDelivery]]); `None` once the deadline was typed by hand
   * in this edit session.
   */
  final case class Draft(order: OrderResponse, baseline: HeaderValues, header: HeaderValues, mfgs: List[MfgRow], deadlineAnchor: Option[String])

  private def parseUuid(value: String): Option[UUID] = Try(UUID.fromString(value.trim).nn).toOption

  private def optionalId(id: Option[UUID]): String = id.fold("")(_.toString)

  private def nonBlank(text: String): Option[String] = Some(text.trim.nn).filter(_.nonEmpty)

  /** The header values of `order`. */
  def headerOf(order: OrderResponse): HeaderValues =
    HeaderValues(
      order.priority,
      order.promisedDeliveryDate.fold("")(DayText.dayOf),
      order.description.getOrElse(""),
      DayText.dayOf(order.deliveryDate),
    )

  /** The values of manufacturing `m` of `order` (its prerequisites come from the order-level graph). */
  def mfgValuesOf(order: OrderResponse, m: ManufacturingResponse): MfgValues =
    val dependsOn = order.dependencies.find(_.manufacturingId == m.id).fold(Set.empty[String])(_.dependsOn.map(_.toString).toSet)
    MfgValues(
      m.description.getOrElse(""),
      DayText.dayOf(m.completionDate),
      m.status,
      optionalId(m.preferredEmployeeId),
      dependsOn,
      m.quantity.toString,
    )

  /** The values of scheduled task `t` of manufacturing `m` (its prerequisites come from the manufacturing's task graph). */
  def taskValuesOf(m: ManufacturingResponse, t: ScheduledTaskDto): TaskValues =
    val dependsOn = m.dependencies.find(_.taskId == t.taskId).fold(Set.empty[String])(_.dependsOn.map(_.toString).toSet)
    TaskValues(Formats.duration(t.expectedMinutes), Formats.duration(t.completedMinutes.getOrElse(0)), optionalId(t.preferredEmployeeId), dependsOn)

  private def freshMfg(order: OrderResponse, m: ManufacturingResponse, newKey: () => Int): MfgRow =
    val values = mfgValuesOf(order, m)
    val rows = MaterialDrafts.rowsOf(m.materials, newKey)
    MfgRow(m, values, values, m.tasks.map(t => freshTask(m, t)), rows, rows)

  private def freshTask(m: ManufacturingResponse, t: ScheduledTaskDto): TaskRow =
    val values = taskValuesOf(m, t)
    TaskRow(t, values, values)

  /** A draft without edits for `order`; `newKey` mints the keys of the material rows. */
  def fromOrder(order: OrderResponse, newKey: () => Int): Draft =
    val header = headerOf(order)
    Draft(order, header, header, order.manufacturings.map(freshMfg(order, _, newKey)), nonBlank(header.delivery))

  // ---- Rebase ------------------------------------------------------------------------------------

  /** The user's value when it differs from the old baseline, else the server's. */
  private def pick[A](baseline: A, current: A, server: A)(using CanEqual[A, A]): A = if current != baseline then current else server

  /** The material lines as compared for a change: the non-blank rows without their keys. */
  private def linesOf(rows: List[MaterialDrafts.Row]): List[(String, String, String)] =
    rows.filterNot(MaterialDrafts.isBlank).map(row => (row.materialId.trim.nn, row.quantity.trim.nn, row.unitPrice.trim.nn))

  /** Server material lines as compared to detect a save: material, quantity and frozen price. */
  private def savedLines(lines: List[MaterialLineResponse]): List[(String, String, String)] =
    lines.map(line => (line.materialId.toString, line.quantity, line.unitPrice))

  private def materialsChanged(row: MfgRow): Boolean = linesOf(row.materials) != linesOf(row.baseMaterials)

  /**
   * The draft moved onto a newer `order` snapshot. Rows that still exist keep the fields the user changed (their baseline moves to the server) and
   * take the server values for the others; new rows are added, removed rows are dropped, and "depends on" ids that no longer exist are dropped. Row
   * order follows the server. `newKey` mints the keys of the material rows taken from the server.
   */
  def rebase(draft: Draft, order: OrderResponse, newKey: () => Int): Draft =
    val serverHeader = headerOf(order)
    val header = HeaderValues(
      pick(draft.baseline.priority, draft.header.priority, serverHeader.priority),
      pick(draft.baseline.deadline, draft.header.deadline, serverHeader.deadline),
      pick(draft.baseline.description, draft.header.description, serverHeader.description),
      pick(draft.baseline.delivery, draft.header.delivery, serverHeader.delivery),
    )
    val mfgIds = order.manufacturings.map(_.id.toString).toSet
    val previous = draft.mfgs.map(row => row.id -> row).toMap
    val mfgs = order.manufacturings.map { m =>
      previous.get(m.id) match
        case None => freshMfg(order, m, newKey)
        case Some(row) =>
          val server = mfgValuesOf(order, m)
          val (base, cur) = (row.baseline, row.current)
          val values = MfgValues(
            pick(base.description, cur.description, server.description),
            pick(base.deadline, cur.deadline, server.deadline),
            pick(base.status, cur.status, server.status),
            pick(base.employeeId, cur.employeeId, server.employeeId),
            pick(base.dependsOn, cur.dependsOn, server.dependsOn).filter(id => mfgIds.contains(id) && id != m.id.toString),
            pick(base.quantity, cur.quantity, server.quantity),
          )
          val serverRows = MaterialDrafts.rowsOf(m.materials, newKey)
          // The user's lines survive unless the server lines changed meanwhile (they were just saved).
          val materials = if materialsChanged(row) && savedLines(m.materials) == savedLines(row.server.materials) then row.materials else serverRows
          val rebased = MfgRow(m, server, values, Nil, serverRows, materials)
          rebased.copy(tasks = rebaseTasks(row, rebased))
    }
    // A following deadline stays aligned with the delivery now shown (a cleared delivery keeps the last one).
    Draft(order, serverHeader, header, mfgs, draft.deadlineAnchor.map(anchor => nonBlank(header.delivery).getOrElse(anchor)))
  end rebase

  /**
   * The task rows of `rebased` (the manufacturing moved onto its new snapshot, still without tasks) from those of `old`. The planned hours follow the
   * expected baseline ([[expectedBaseline]], the rescaled server hours while a new ×N is unsaved) unless typed by hand (`expectedEdited`): those
   * stay, and stop being hand edits once the server holds them with no ×N pending.
   */
  private def rebaseTasks(old: MfgRow, rebased: MfgRow): List[TaskRow] =
    val m = rebased.server
    val templateIds = m.tasks.map(_.taskId.toString).toSet
    val previous = old.tasks.map(row => row.id -> row).toMap
    m.tasks.map { t =>
      val fresh = freshTask(m, t)
      val newExpected = expectedBaseline(rebased, fresh)
      previous.get(t.id) match
        case None => fresh.copy(current = fresh.current.copy(expected = newExpected))
        case Some(row) =>
          val server = fresh.baseline
          val (base, cur) = (row.baseline, row.current)
          val confirmed = rebased.targetQuantity.isEmpty && Formats.parseDuration(cur.expected).contains(t.expectedMinutes)
          val edited = row.expectedEdited && !confirmed
          val values = TaskValues(
            if edited then cur.expected else newExpected,
            pick(base.completed, cur.completed, server.completed),
            pick(base.employeeId, cur.employeeId, server.employeeId),
            pick(base.dependsOn, cur.dependsOn, server.dependsOn).filter(id => templateIds.contains(id) && id != t.taskId.toString),
          )
          TaskRow(t, server, values, edited)
    }
  end rebaseTasks

  // ---- Updates (used by the view) ----------------------------------------------------------------

  def updateHeader(draft: Draft)(change: HeaderValues => HeaderValues): Draft = draft.copy(header = change(draft.header))

  /**
   * The customer delivery set to `day`. Unless the work deadline was typed by hand in this edit session, it shifts by as many days as the delivery
   * moved from the one it is aligned with, so the lead between the two is kept. A cleared (or unreadable) delivery leaves the deadline as it is.
   */
  def setDelivery(draft: Draft, day: String): Draft =
    val header = draft.header.copy(delivery = day)
    val shifted = for
      anchor <- draft.deadlineAnchor
      target <- nonBlank(day)
      delta <- OrderDrafts.daysBetween(anchor, target)
    yield (OrderDrafts.shiftDay(draft.header.deadline, delta).getOrElse(draft.header.deadline), target)
    shifted match
      case Some((deadline, target)) => draft.copy(header = header.copy(deadline = deadline), deadlineAnchor = Some(target))
      case None => draft.copy(header = header)

  /** The work deadline typed by hand: from now on it no longer follows the customer delivery. */
  def setDeadline(draft: Draft, day: String): Draft = draft.copy(header = draft.header.copy(deadline = day), deadlineAnchor = None)

  /** "↺ Usa proposta": the deadline proposed for the customer delivery, which follows the delivery again; nothing while the delivery is blank. */
  def useProposedDeadline(draft: Draft): Draft =
    nonBlank(draft.header.delivery).fold(draft) { delivery =>
      draft.copy(header = draft.header.copy(deadline = OrderDrafts.proposedDeadline(delivery)), deadlineAnchor = Some(delivery))
    }

  /** The new work deadline when it moved with the customer delivery ([[setDelivery]]): both changed and the deadline was not typed by hand. */
  def deadlineMovedWithDelivery(draft: Draft): Option[String] =
    val (base, cur) = (draft.baseline, draft.header)
    nonBlank(cur.deadline).filter(deadline =>
      draft.deadlineAnchor.isDefined && deadline != base.deadline.trim && cur.delivery.trim.nn != base.delivery.trim,
    )

  /**
   * The codes of the manufacturings whose deadline falls after the customer delivery, when the delivery was changed in this session; empty otherwise
   * (or while the delivery is blank).
   */
  def mfgsAfterNewDelivery(draft: Draft): List[String] =
    val delivery = draft.header.delivery.trim.nn
    if delivery.isEmpty || delivery == draft.baseline.delivery.trim then Nil
    else draft.mfgs.filter(row => isAfterDelivery(row.current.deadline, delivery)).map(_.code)

  /** Whether the day `deadline` falls after the day `delivery` (both `yyyy-MM-dd`; false while either is blank). */
  def isAfterDelivery(deadline: String, delivery: String): Boolean =
    val (d, c) = (deadline.trim.nn, delivery.trim.nn)
    d.nonEmpty && c.nonEmpty && d > c

  def updateMfg(draft: Draft, mfgId: UUID)(change: MfgValues => MfgValues): Draft =
    draft.copy(mfgs = draft.mfgs.map(row => if row.id == mfgId then row.copy(current = change(row.current)) else row))

  /**
   * The multiplier ×N of manufacturing `mfgId` set to `text`. The planned hours not typed by hand (`expectedEdited`) follow the new expected
   * baseline: the server hours rescaled to a valid new ×N, the server hours otherwise.
   */
  def setQuantity(draft: Draft, mfgId: UUID, text: String): Draft =
    draft.copy(mfgs = draft.mfgs.map { row =>
      if row.id != mfgId then row
      else
        val next = row.copy(current = row.current.copy(quantity = text))
        next.copy(tasks = row.tasks.map { task =>
          if task.expectedEdited then task
          else task.copy(current = task.current.copy(expected = expectedBaseline(next, task)))
        })
    })

  /**
   * The planned hours of task `taskId` typed by hand (the "Previste" input): set to `text` and marked `expectedEdited`, even when `text` equals the
   * value shown, so they no longer follow a new ×N.
   */
  def setExpected(draft: Draft, mfgId: UUID, taskId: UUID, text: String): Draft =
    draft.copy(mfgs = draft.mfgs.map { row =>
      if row.id != mfgId then row
      else
        row.copy(tasks = row.tasks.map { task =>
          if task.id == taskId then task.copy(current = task.current.copy(expected = text), expectedEdited = true) else task
        })
    })

  /** The values of task `taskId` changed by `change`; a change of the planned hours marks them as typed by hand (`expectedEdited`). */
  def updateTask(draft: Draft, mfgId: UUID, taskId: UUID)(change: TaskValues => TaskValues): Draft =
    def edit(task: TaskRow): TaskRow =
      val next = change(task.current)
      task.copy(current = next, expectedEdited = task.expectedEdited || next.expected != task.current.expected)
    draft.copy(mfgs = draft.mfgs.map { row =>
      if row.id == mfgId then row.copy(tasks = row.tasks.map(task => if task.id == taskId then edit(task) else task))
      else row
    })

  def updateMaterials(draft: Draft, mfgId: UUID)(change: List[MaterialDrafts.Row] => List[MaterialDrafts.Row]): Draft =
    draft.copy(mfgs = draft.mfgs.map(row => if row.id == mfgId then row.copy(materials = change(row.materials)) else row))

  // ---- Fields, changes and issues ----------------------------------------------------------------

  enum HeaderPart derives CanEqual:
    case Priority, Deadline, Description, Delivery

  enum MfgPart derives CanEqual:
    case Description, Deadline, Status, Employee, Dependencies, Materials, Quantity

  enum TaskPart derives CanEqual:
    case Employee, Expected, Completed, Dependencies

  /** An editable field of the page: what a change or an issue points to. */
  enum EditField derives CanEqual:
    case Header(part: HeaderPart)
    case Mfg(mfgId: UUID, part: MfgPart)
    case Task(mfgId: UUID, taskId: UUID, part: TaskPart)

    /** The manufacturing the field belongs to (its card), if any. */
    def card: Option[UUID] = this match
      case Header(_) => None
      case Mfg(id, _) => Some(id)
      case Task(id, _, _) => Some(id)

  /** The stable DOM id of a field (prefix `oe-`, so it never collides with the create page's `oc-` ids). */
  def domId(field: EditField): String = field match
    case EditField.Header(HeaderPart.Priority) => "oe-priority"
    case EditField.Header(HeaderPart.Deadline) => "oe-deadline"
    case EditField.Header(HeaderPart.Description) => "oe-description"
    case EditField.Header(HeaderPart.Delivery) => "oe-delivery"
    case EditField.Mfg(id, MfgPart.Description) => s"oe-mfg-$id-description"
    case EditField.Mfg(id, MfgPart.Deadline) => s"oe-mfg-$id-deadline"
    case EditField.Mfg(id, MfgPart.Status) => s"oe-mfg-$id-status"
    case EditField.Mfg(id, MfgPart.Employee) => s"oe-mfg-$id-employee"
    case EditField.Mfg(id, MfgPart.Dependencies) => s"oe-mfg-$id-dependencies"
    case EditField.Mfg(id, MfgPart.Materials) => s"oe-mfg-$id-materials"
    case EditField.Mfg(id, MfgPart.Quantity) => s"oe-mfg-$id-quantity"
    case EditField.Task(_, id, TaskPart.Employee) => s"oe-task-$id-employee"
    case EditField.Task(_, id, TaskPart.Expected) => s"oe-task-$id-expected"
    case EditField.Task(_, id, TaskPart.Completed) => s"oe-task-$id-completed"
    case EditField.Task(_, id, TaskPart.Dependencies) => s"oe-task-$id-dependencies"

  /** One unsaved change, e.g. «Testata: priorità», «MFG-01 · Cucitura: ore fatte», «MFG-02: materiali». */
  final case class Change(field: EditField, label: String) derives CanEqual

  /**
   * One value that cannot be sent: `message` is the inline text under the field (capitalized, e.g. «Usa il formato h:mm (es. 1:35)»), `context` names
   * the field in the checklist (e.g. «MFG-01 · Cucitura, ore fatte»).
   */
  final case class Issue(field: EditField, context: String, message: String) derives CanEqual:
    /** The checklist line: «context: message», the message decapitalized. */
    def text: String = s"$context: ${message.headOption.fold(message)(first => s"${first.toLower}${message.drop(1)}")}"

  private def durationChanged(baseline: String, current: String): Boolean = Formats.parseDuration(baseline) != Formats.parseDuration(current)

  private def headerChanges(draft: Draft): List[HeaderPart] =
    val (base, cur) = (draft.baseline, draft.header)
    List(
      Option.when(cur.priority != base.priority)(HeaderPart.Priority),
      Option.when(cur.deadline.trim.nn != base.deadline.trim)(HeaderPart.Deadline),
      Option.when(cur.description.trim.nn != base.description.trim)(HeaderPart.Description),
      Option.when(cur.delivery.trim.nn != base.delivery.trim)(HeaderPart.Delivery),
    ).flatten

  private def mfgChanges(row: MfgRow): List[MfgPart] =
    val (base, cur) = (row.baseline, row.current)
    List(
      Option.when(cur.description.trim.nn != base.description.trim)(MfgPart.Description),
      Option.when(cur.deadline.trim.nn != base.deadline.trim)(MfgPart.Deadline),
      Option.when(cur.status != base.status)(MfgPart.Status),
      Option.when(cur.employeeId != base.employeeId)(MfgPart.Employee),
      Option.when(cur.dependsOn != base.dependsOn)(MfgPart.Dependencies),
      Option.when(materialsChanged(row))(MfgPart.Materials),
      Option.when(OrderDrafts.parseQuantity(cur.quantity) != Some(row.quantity))(MfgPart.Quantity),
    ).flatten

  /** The changes of task `row` of manufacturing `mfg`: its planned hours are compared with the [[expectedBaseline]]. */
  private def taskChanges(mfg: MfgRow, row: TaskRow): List[TaskPart] =
    val (base, cur) = (row.baseline, row.current)
    List(
      Option.when(cur.employeeId != base.employeeId)(TaskPart.Employee),
      Option.when(durationChanged(expectedBaseline(mfg, row), cur.expected))(TaskPart.Expected),
      Option.when(durationChanged(base.completed, cur.completed))(TaskPart.Completed),
      Option.when(cur.dependsOn != base.dependsOn)(TaskPart.Dependencies),
    ).flatten

  private def headerLabel(part: HeaderPart): String = part match
    case HeaderPart.Priority => "priorità"
    case HeaderPart.Deadline => "deadline fine lavorazione"
    case HeaderPart.Description => "descrizione"
    case HeaderPart.Delivery => "consegna cliente"

  private def mfgLabel(part: MfgPart): String = part match
    case MfgPart.Description => "descrizione"
    case MfgPart.Deadline => "deadline"
    case MfgPart.Status => "stato"
    case MfgPart.Employee => "dipendente preferito"
    case MfgPart.Dependencies => "dipendenze"
    case MfgPart.Materials => "materiali"
    case MfgPart.Quantity => "quantità (×N)"

  private def taskLabel(part: TaskPart): String = part match
    case TaskPart.Employee => "dipendente"
    case TaskPart.Expected => "ore previste"
    case TaskPart.Completed => "ore fatte"
    case TaskPart.Dependencies => "dipendenze"

  /** «code · task name», how a task is named in the change and issue lists. */
  private def taskSubject(row: MfgRow, task: TaskRow, taskName: UUID => String): String = s"${row.code} · ${taskName(task.templateTaskId)}"

  /** Every unsaved change, in page order: the header, then each manufacturing with its tasks. `taskName` names a template task. */
  def changes(draft: Draft, taskName: UUID => String): List[Change] =
    headerChanges(draft).map(part => Change(EditField.Header(part), s"Testata: ${headerLabel(part)}")) ++
      draft.mfgs.flatMap { row =>
        mfgChanges(row).map(part => Change(EditField.Mfg(row.id, part), s"${row.code}: ${mfgLabel(part)}")) ++
          row.tasks.flatMap(task =>
            taskChanges(row, task).map(part =>
              Change(EditField.Task(row.id, task.id, part), s"${taskSubject(row, task, taskName)}: ${taskLabel(part)}"),
            ),
          )
      }

  /** True while some value differs from the server one. */
  def isDirty(draft: Draft): Boolean =
    headerChanges(draft).nonEmpty || draft.mfgs.exists(isMfgDirty)

  /** True while some value of manufacturing `row` (or of its tasks or materials) differs from the server one: its card shows "non salvata". */
  def isMfgDirty(row: MfgRow): Boolean = mfgChanges(row).nonEmpty || row.tasks.exists(task => taskChanges(row, task).nonEmpty)

  /** Inline message of a multiplier ×N that is not a whole number from 1 to [[OrderDrafts.maxQuantity]]. */
  val quantityInvalid: String = s"Indica un numero intero da 1 a ${OrderDrafts.maxQuantity}"

  /** Inline message of a cleared customer delivery. */
  val deliveryRequired: String = "Data di consegna cliente obbligatoria"

  /** Inline message of a blank duration. */
  val durationRequired: String = "Indica le ore (h:mm, es. 1:35)"

  /** Inline message of an unreadable duration (e.g. "1.30"). */
  val durationFormat: String = "Usa il formato h:mm (es. 1:35)"

  /** Inline message of planned hours below one minute. */
  val expectedTooLow: String = "Le ore previste devono essere almeno 0:01"

  /** The issue of a duration text, if any: blank, unreadable, or (for planned hours, `atLeastOne`) zero. */
  def durationIssue(text: String, atLeastOne: Boolean): Option[String] =
    if text.trim.nn.isEmpty then Some(durationRequired)
    else
      Formats.parseDuration(text) match
        case None => Some(durationFormat)
        case Some(minutes) if atLeastOne && minutes < 1 => Some(expectedTooLow)
        case Some(_) => None

  /**
   * Every value that cannot be sent, in page order: a cleared customer delivery or work deadline (header or manufacturing), an invalid multiplier ×N,
   * unreadable or blank durations, planned hours below one minute, and the messages of changed material lines checked against `materials(mfgId)`.
   */
  def issues(draft: Draft, taskName: UUID => String, materials: UUID => MaterialDrafts.Context): List[Issue] =
    val delivery = Option
      .when(draft.header.delivery.trim.nn.isEmpty)(Issue(EditField.Header(HeaderPart.Delivery), "Testata, consegna cliente", deliveryRequired))
      .toList
    val header = Option
      .when(draft.header.deadline.trim.nn.isEmpty && draft.baseline.deadline.trim.nn.nonEmpty)(
        Issue(EditField.Header(HeaderPart.Deadline), "Testata, deadline fine lavorazione", "Deadline fine lavorazione obbligatoria"),
      )
      .toList
    delivery ++ header ++ draft.mfgs.flatMap { row =>
      val deadline = Option
        .when(row.current.deadline.trim.nn.isEmpty)(Issue(EditField.Mfg(row.id, MfgPart.Deadline), s"${row.code}, deadline", "Deadline obbligatoria"))
        .toList
      val quantity = Option
        .when(OrderDrafts.parseQuantity(row.current.quantity).isEmpty)(
          Issue(EditField.Mfg(row.id, MfgPart.Quantity), s"${row.code}, quantità", quantityInvalid),
        )
        .toList
      val tasks = row.tasks.flatMap { task =>
        val subject = taskSubject(row, task, taskName)
        durationIssue(task.current.expected, true).map(m =>
          Issue(EditField.Task(row.id, task.id, TaskPart.Expected), s"$subject, ore previste", m),
        ) ++
          durationIssue(task.current.completed, false).map(m => Issue(EditField.Task(row.id, task.id, TaskPart.Completed), s"$subject, ore fatte", m))
      }
      val lines =
        if materialsChanged(row) then
          MaterialDrafts
            .errors(row.materials, materials(row.id))
            .map(m => Issue(EditField.Mfg(row.id, MfgPart.Materials), s"${row.code}, materiali", m))
        else Nil
      deadline ++ quantity ++ tasks ++ lines
    }
  end issues

  // ---- Effects -----------------------------------------------------------------------------------

  /** One request that saves part of the draft; each returns the updated order. Executed in list order, stopping at the first failure. */
  enum EditOp derives CanEqual:
    case UpdateOrder(request: OrderUpdateRequest)
    case UpdateMfg(mfgId: UUID, request: ManufacturingUpdateRequest)
    case SetMfgEmployee(mfgId: UUID, employeeId: Option[UUID])
    case UpdateTask(mfgId: UUID, taskId: UUID, request: TaskProgressUpdateRequest)
    case SetTaskEmployee(mfgId: UUID, taskId: UUID, employeeId: Option[UUID])
    case OrderDependencies(request: OrderDependenciesUpdateRequest)
    case TaskDependencies(mfgId: UUID, request: TaskDependenciesUpdateRequest)
    case Materials(mfgId: UUID, lines: List[MaterialLineDto])

  /**
   * The requests that save the changes of a draft without [[issues]], only what changed: the order fields, the manufacturing fields (with the new
   * multiplier ×N, which the server applies first, rescaling the hours and the materials), the preferred employees, the task hours typed by hand
   * (absolute values, after the rescale) (only the changed one of the two, so hours recorded meanwhile by the workshop are not overwritten), the
   * dependency graphs (each replaced whole), then the material lines (replaced whole, checked against `materials(mfgId)`).
   */
  def effects(draft: Draft, materials: UUID => MaterialDrafts.Context): List[EditOp] =
    val header = headerChanges(draft)
    val orderUpdate = Option.when(header.nonEmpty)(
      EditOp.UpdateOrder(
        OrderUpdateRequest(
          Option.when(header.contains(HeaderPart.Priority))(draft.header.priority),
          Option.when(header.contains(HeaderPart.Deadline))(Formats.toIso(draft.header.deadline.trim.nn)),
          Option.when(header.contains(HeaderPart.Description))(draft.header.description.trim.nn),
          Option.when(header.contains(HeaderPart.Delivery))(Formats.toIso(draft.header.delivery.trim.nn)),
        ),
      ),
    )
    val byMfg = draft.mfgs.map(row => row -> mfgChanges(row))
    val mfgUpdates = byMfg.flatMap { (row, parts) =>
      val description = Option.when(parts.contains(MfgPart.Description))(row.current.description.trim.nn)
      val deadline = Option.when(parts.contains(MfgPart.Deadline))(Formats.toIso(row.current.deadline.trim.nn))
      val status = Option.when(parts.contains(MfgPart.Status))(row.current.status)
      val quantity = Option.when(parts.contains(MfgPart.Quantity))(row.targetQuantity).flatten
      Option.when(description.isDefined || deadline.isDefined || status.isDefined || quantity.isDefined)(
        EditOp.UpdateMfg(row.id, ManufacturingUpdateRequest(description, deadline, status, None, quantity)),
      )
    }
    val mfgEmployees = byMfg.collect {
      case (row, parts) if parts.contains(MfgPart.Employee) => EditOp.SetMfgEmployee(row.id, parseUuid(row.current.employeeId))
    }
    val byTask = draft.mfgs.flatMap(row => row.tasks.map(task => (row, task, taskChanges(row, task))))
    val taskUpdates = byTask.flatMap { (row, task, parts) =>
      val completed = Option.when(parts.contains(TaskPart.Completed))(Formats.parseDuration(task.current.completed)).flatten
      val expected = Option.when(parts.contains(TaskPart.Expected))(Formats.parseDuration(task.current.expected)).flatten
      Option.when(completed.isDefined || expected.isDefined)(EditOp.UpdateTask(row.id, task.id, TaskProgressUpdateRequest(completed, expected)))
    }
    val taskEmployees = byTask.collect {
      case (row, task, parts) if parts.contains(TaskPart.Employee) => EditOp.SetTaskEmployee(row.id, task.id, parseUuid(task.current.employeeId))
    }
    val orderDependencies = Option.when(byMfg.exists(_._2.contains(MfgPart.Dependencies)))(
      EditOp.OrderDependencies(
        OrderDependenciesUpdateRequest(
          draft.mfgs.flatMap { row =>
            val dependsOn = row.current.dependsOn.toList.sorted.flatMap(parseUuid).filter(_ != row.id)
            Option.when(dependsOn.nonEmpty)(ManufacturingDependencyDto(row.id, dependsOn))
          },
        ),
      ),
    )
    val taskDependencies = draft.mfgs.flatMap { row =>
      Option.when(row.tasks.exists(task => task.current.dependsOn != task.baseline.dependsOn))(
        EditOp.TaskDependencies(
          row.id,
          TaskDependenciesUpdateRequest(
            row.tasks.flatMap { task =>
              val dependsOn = task.current.dependsOn.toList.sorted.flatMap(parseUuid).filter(_ != task.templateTaskId)
              Option.when(dependsOn.nonEmpty)(TaskDependencyDto(task.templateTaskId, dependsOn))
            }
              .distinctBy(_.taskId),
          ),
        ),
      )
    }
    val materialUpdates = byMfg.flatMap { (row, parts) =>
      if parts.contains(MfgPart.Materials) then MaterialDrafts.request(row.materials, materials(row.id)).toOption.map(EditOp.Materials(row.id, _))
      else None
    }
    orderUpdate.toList ++ mfgUpdates ++ mfgEmployees ++ taskUpdates ++ taskEmployees ++ orderDependencies ++ taskDependencies ++ materialUpdates
  end effects

  // ---- Multiplier ×N ----------------------------------------------------------------------------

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

  // ---- Stock warnings ----------------------------------------------------------------------------

  /**
   * The material lines of the order that still need stock: the current (possibly edited) lines of every saved manufacturing that is not completed.
   * The server leaves the order out of the demand it reports (`excludeOrder`), so these lines are added back to the edited ones.
   */
  def demandRows(draft: Draft): List[MaterialDrafts.Row] = draft.mfgs.filter(_.needsStock).flatMap(_.materials)

  /**
   * The non-blocking stock warnings of the page (see [[OrderDrafts.stockWarnings]]): the lines of [[demandRows]] plus `newRows` (the manufacturings
   * being added) against the `requirements` read without this order.
   */
  def stockWarnings(
      draft: Draft,
      newRows: List[MaterialDrafts.Row],
      requirements: List[MaterialRequirementResponse],
  ): Map[UUID, OrderDrafts.StockWarning] =
    OrderDrafts.stockWarnings(demandRows(draft) ++ newRows, requirements)

  // ---- Structural operations ---------------------------------------------------------------------

  /**
   * The issues of the inline "+ Task" row of a saved manufacturing whose template tasks are `present`: a selected task not already in it, and a
   * readable duration of at least one minute. Messages are inline (capitalized).
   */
  def newTaskIssues(state: TaskState, present: Set[UUID]): List[(TaskField, String)] =
    val task = parseUuid(state.taskId) match
      case None => Some(TaskField.Task -> "Seleziona un task")
      case Some(id) if present.contains(id) => Some(TaskField.Task -> "Task già presente in questa lavorazione")
      case Some(_) => None
    task.toList ++ durationIssue(state.hours, true).map(TaskField.Duration -> _)

  /** The request of a valid inline "+ Task" row (see [[newTaskIssues]]). */
  def addTaskRequest(state: TaskState): Option[AddTaskRequest] =
    for
      taskId <- parseUuid(state.taskId)
      minutes <- Formats.parseDuration(state.hours)
    yield AddTaskRequest(taskId, minutes, Nil, parseUuid(state.employeeId))

  /** The manufacturings of `after` that were not in `before` (the one just added). */
  def addedManufacturings(before: OrderResponse, after: OrderResponse): List[ManufacturingResponse] =
    val known = before.manufacturings.map(_.id).toSet
    after.manufacturings.filterNot(m => known.contains(m.id))
end OrderEditDraft
