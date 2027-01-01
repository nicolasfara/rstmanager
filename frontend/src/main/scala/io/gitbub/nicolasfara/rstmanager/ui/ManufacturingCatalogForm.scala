package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.*

import io.gitbub.nicolasfara.rstmanager.ui.FormValidation.{ messages, FieldIssue }

/**
 * Pure (DOM-free) state of the manufacturing-catalog create/edit form: loading a stored template, request building, the live total duration and
 * field-addressed validation. Task rows are identified by a stable `key` (injected by the caller), so their issues and DOM ids survive reordering.
 * The per-unit materials ("Materiali per unità") reuse the rows and checks of [[MaterialDrafts]] without the price.
 */
object ManufacturingCatalogForm:

  /** One task of the template: the catalog task, its dependencies (task ids), the default employee and the duration (`h:mm`). */
  final case class TaskRow(key: Int, taskId: String, dependsOn: Set[String], employeeId: String, hours: String) derives CanEqual

  /** The fields that can carry a validation issue. */
  enum Field derives CanEqual:
    case Code
    case Name
    case Tasks
    case RowTask(key: Int)
    case RowDuration(key: Int)
    case Materials

  /** DOM id of the task select of row `key`. */
  def rowTaskId(key: Int): String = s"mfg-row-$key-task"

  /** DOM id of the duration input of row `key`. */
  def rowDurationId(key: Int): String = s"mfg-row-$key-duration"

  /** DOM id of the task block (its inline error and touch tracking). */
  val tasksId = "mfg-tasks"

  /** DOM id of the materials block (target of a material issue). */
  val materialsId = "mfg-materials"

  /** DOM id of the control of `field` (label `for`, inline error anchor). */
  def fieldId(field: Field): String = field match
    case Field.Code => "mfg-code"
    case Field.Name => "mfg-name"
    case Field.Tasks => tasksId
    case Field.RowTask(key) => rowTaskId(key)
    case Field.RowDuration(key) => rowDurationId(key)
    case Field.Materials => materialsId

  final case class State(
      editingId: Option[UUID],
      code: String,
      codeManuallyEdited: Boolean,
      name: String,
      description: String,
      taskRows: List[TaskRow],
      materials: List[MaterialDrafts.Row] = Nil,
  ) derives CanEqual:
    /**
     * The issues in form order: code, name, then the task block. With no task picked at all there is a single "pick a task" issue; otherwise each row
     * reports a missing task (only when there are several rows), a repeated task (the server rejects duplicates) and a missing or malformed duration
     * (`h:mm`, or whole hours; 0 is allowed).
     */
    def issues: List[FieldIssue[Field]] =
      val header = List(
        Option.when(code.trim.nn.isEmpty)(FieldIssue(Field.Code, "Codice obbligatorio")),
        Option.when(name.trim.nn.isEmpty)(FieldIssue(Field.Name, "Nome obbligatorio")),
      ).flatten
      val rows =
        if !taskRows.exists(_.taskId.nonEmpty) then List(FieldIssue(Field.Tasks, "Seleziona almeno un task"))
        else
          taskRows.zipWithIndex.flatMap { (row, index) =>
            val prefix = s"Task ${index + 1}"
            if row.taskId.isEmpty then List(FieldIssue(Field.RowTask(row.key), s"$prefix: seleziona un task o rimuovi la riga"))
            else
              val repeated = taskRows.take(index).exists(_.taskId == row.taskId)
              List(
                Option.when(repeated)(FieldIssue(Field.RowTask(row.key), s"$prefix: task già presente in questa lavorazione")),
                if row.hours.trim.nn.isEmpty then Some(FieldIssue(Field.RowDuration(row.key), s"$prefix: durata obbligatoria"))
                else
                  Option.when(Formats.parseDuration(row.hours).isEmpty)(
                    FieldIssue(Field.RowDuration(row.key), s"$prefix: durata non valida (usa h:mm, es. 1:30, o ore intere)"),
                  ),
              ).flatten
          }
      header ++ rows
    end issues

    def errors: List[String] = issues.messages

    /**
     * The issues of the per-unit materials checked against `context` (see [[MaterialDrafts.quantityRequest]]); they always block the submit. While
     * the warehouse materials are not `loaded` (loading, or the load failed) a line that cannot be checked is preceded by an issue saying so; the
     * stored lines of the template stay valid, since `context` knows them.
     */
    def materialIssues(context: MaterialDrafts.Context, loaded: Boolean): List[FieldIssue[Field]] =
      val lines = MaterialDrafts.quantityErrors(materials, context).map(message => FieldIssue(Field.Materials, s"Materiali — $message"))
      val notLoaded = Option.when(!loaded && lines.nonEmpty)(
        FieldIssue(Field.Materials, "Materiali — elenco del magazzino non disponibile: attendi il caricamento o ricarica la pagina prima di salvare"),
      )
      notLoaded.toList ++ lines

    /** Sum of the valid durations of the rows with a task (a malformed duration counts as 0 until fixed). */
    def totalMinutes: Int = taskRows.filter(_.taskId.nonEmpty).flatMap(row => Formats.parseDuration(row.hours)).sum

    /**
     * The request for the current state. `catalogMinutes` (task id -> catalog duration) decides the overrides: a duration is sent only when it
     * differs from the catalog task's, so untouched tasks keep following the catalog. The per-unit materials are always sent explicitly (an empty
     * list when every line was removed: an absent list keeps the stored ones on update); invalid lines give their messages instead of a request.
     */
    def request(catalogMinutes: Map[String, Int], context: MaterialDrafts.Context): Either[List[String], ManufacturingCatalogRequest] =
      val selectedIds = taskRows.flatMap(row => Uuids.parse(row.taskId))
      val selectedStrings = selectedIds.map(_.toString).toSet
      val dependencies = taskRows.flatMap { row =>
        Uuids.parse(row.taskId).map { taskId =>
          val dependsOn = row.dependsOn.toList.filter(id => selectedStrings.contains(id) && id != taskId.toString).flatMap(Uuids.parse)
          ManufacturingCatalogDependencyDto(taskId, dependsOn)
        }
      }
      val defaultEmployees = taskRows.flatMap { row =>
        for
          taskId <- Uuids.parse(row.taskId)
          employeeId <- Uuids.parse(row.employeeId)
        yield TaskDefaultEmployeeDto(taskId, employeeId)
      }
      val taskDurations = taskRows.flatMap { row =>
        for
          taskId <- Uuids.parse(row.taskId)
          minutes <- Formats.parseDuration(row.hours)
          if catalogMinutes.get(row.taskId).forall(_ != minutes)
        yield TaskDurationOverrideDto(taskId, minutes)
      }
      MaterialDrafts.quantityRequest(materials, context).map { lines =>
        ManufacturingCatalogRequest(
          code.trim.nn,
          name.trim.nn,
          FormText.optional(description),
          selectedIds,
          dependencies,
          Some(defaultEmployees),
          Some(taskDurations),
          Some(lines),
        )
      }
    end request
  end State

  /** A blank form proposing `code`, with one empty task row keyed `rowKey`. */
  def fresh(code: String, rowKey: Int): State = State(None, code, false, "", "", List(emptyRow(rowKey)))

  def emptyRow(key: Int): TaskRow = TaskRow(key, "", Set.empty, "", "")

  /**
   * Loads a stored template: one row per task (keys from `newKey`), its duration being the override or else the catalog task's, and its materials.
   */
  def fromResponse(manufacturing: ManufacturingCatalogResponse, newKey: () => Int): State =
    val dependencyMap = manufacturing.dependencies.map(d => d.taskId.toString -> d.dependsOn.map(_.toString).toSet).toMap
    val defaultEmployeeMap = manufacturing.defaultEmployees.map(d => d.taskId.toString -> d.employeeId.toString).toMap
    val overrideMinutesMap = manufacturing.taskDurations.map(h => h.taskId.toString -> h.minutes).toMap
    val catalogMinutesMap = manufacturing.tasks.map(task => task.id.toString -> task.requiredMinutes).toMap
    State(
      Some(manufacturing.id),
      manufacturing.code,
      false,
      manufacturing.name,
      manufacturing.description.getOrElse(""),
      manufacturing.taskIds.map { id =>
        val key = id.toString
        val minutes = overrideMinutesMap.getOrElse(key, catalogMinutesMap.getOrElse(key, 0))
        TaskRow(newKey(), key, dependencyMap.getOrElse(key, Set.empty), defaultEmployeeMap.getOrElse(key, ""), Formats.duration(minutes))
      },
      MaterialDrafts.rowsOfCatalog(manufacturing.materials, newKey),
    )
  end fromResponse

  /**
   * The tasks of `manufacturing` in the list, each with its default employee named from `employeeNames` (by id) when known: "Taglio (Mario Rossi),
   * Cucitura".
   */
  def tasksSummary(manufacturing: ManufacturingCatalogResponse, employeeNames: Map[UUID, String]): String =
    val defaults = manufacturing.defaultEmployees.map(d => d.taskId -> d.employeeId).toMap
    manufacturing.tasks.map { task =>
      defaults.get(task.id).flatMap(employeeNames.get).fold(task.name)(employee => s"${task.name} ($employee)")
    }.mkString(", ")

  /** The per-unit materials of `manufacturing` in the list: "TES-001 2,5 m, VIT-6 4 pz (archiviato)"; empty without materials. */
  def materialsSummary(manufacturing: ManufacturingCatalogResponse): String =
    manufacturing.materials.map { line =>
      val code = line.internalCode.getOrElse(Formats.shortId(line.materialId))
      s"$code ${WarehouseFormats.formatQty(line.quantity, line.unit)}${if line.archived then " (archiviato)" else ""}"
    }.mkString(", ")
end ManufacturingCatalogForm
