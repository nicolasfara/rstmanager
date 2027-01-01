package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.gitbub.nicolasfara.rstmanager.Equality.given
import io.gitbub.nicolasfara.rstmanager.ui.OrderEditDraft.*

/** The fields of the "Modifica ordine" draft ([[OrderEditDraft]]), its changes to save and the issues that block the save. */
object OrderEditReview:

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

  private[ui] def durationChanged(baseline: String, current: String): Boolean = Formats.parseDuration(baseline) != Formats.parseDuration(current)

  private[ui] def headerChanges(draft: Draft): List[HeaderPart] =
    val (base, cur) = (draft.baseline, draft.header)
    List(
      Option.when(cur.priority != base.priority)(HeaderPart.Priority),
      Option.when(cur.deadline.trim.nn != base.deadline.trim)(HeaderPart.Deadline),
      Option.when(cur.description.trim.nn != base.description.trim)(HeaderPart.Description),
      Option.when(cur.delivery.trim.nn != base.delivery.trim)(HeaderPart.Delivery),
    ).flatten

  private[ui] def mfgChanges(row: MfgRow): List[MfgPart] =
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
  private[ui] def taskChanges(mfg: MfgRow, row: TaskRow): List[TaskPart] =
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
end OrderEditReview
