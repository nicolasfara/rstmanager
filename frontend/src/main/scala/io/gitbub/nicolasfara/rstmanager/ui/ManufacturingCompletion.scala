package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.gitbub.nicolasfara.rstmanager.api.Dtos.ScheduledTaskDto

/**
 * Pure (DOM-free) rules and copy of the manufacturing page ([[ManufacturingDetailView]]): the aggregated progress, what completing one task closes
 * with it, and the texts of its confirmation dialogs and toasts.
 */
object ManufacturingCompletion:

  /** Hours done and hours expected (minutes) over all the tasks of a manufacturing. */
  def progress(tasks: List[ScheduledTaskDto]): (Int, Int) =
    (tasks.map(_.completedMinutes.getOrElse(0)).sum, tasks.map(_.expectedMinutes).sum)

  /** The tasks still to be completed, in the given order. */
  def openTasks(tasks: List[ScheduledTaskDto]): List[ScheduledTaskDto] = tasks.filterNot(TaskGraphLayout.isCompleted)

  /** Whether completing the tasks `completing` (scheduled ids) leaves no task of the manufacturing (`tasks`) open, so it is completed too. */
  def completesManufacturing(tasks: List[ScheduledTaskDto], completing: Set[UUID]): Boolean =
    openTasks(tasks).forall(task => completing.contains(task.id))

  /** Confirm label of the dialog completing a task with its `dependencyCount` open dependencies: the total number of tasks completed. */
  def completeWithDependenciesLabel(dependencyCount: Int): String = s"Completa ${dependencyCount + 1} task"

  /**
   * Message of the dialog shown when "Segna completato" hits a task (`name`) whose dependencies `openDependencies` (names, every open one,
   * transitively) are still open: they will be completed with it. When nothing else stays open the manufacturing is completed too and, when it is the
   * last open one of its order, the order (`completesOrder`, its number) as well.
   */
  def completeWithDependenciesMessage(
      name: String,
      openDependencies: List[String],
      completesManufacturing: Boolean,
      completesOrder: Option[String],
  ): String =
    val dependencies = openDependencies match
      case single :: Nil => s"Verrà segnato come completato anche 1 task da cui dipende, ancora aperto: $single."
      case many => s"Verranno segnati come completati anche ${many.size} task da cui dipende, ancora aperti: ${many.mkString(", ")}."
    val manufacturing =
      if !completesManufacturing then ""
      else
        " Non resteranno task aperti: anche la lavorazione sarà completata." +
          completesOrder.fold("")(number => s" È l'ultima lavorazione aperta: anche l'ordine $number sarà completato.")
    s"«$name» dipende da task non ancora completati. $dependencies$manufacturing"
  end completeWithDependenciesMessage

  /**
   * Toast after completing the task `name` with `dependencyCount` open dependencies, naming what the server completed with it: the manufacturing
   * (`manufacturingCompleted`) and the order (`orderCompleted`, its number).
   */
  def taskCompletedMessage(name: String, dependencyCount: Int, manufacturingCompleted: Boolean, orderCompleted: Option[String]): String =
    val task = dependencyCount match
      case 0 => s"Task «$name» completato"
      case 1 => s"Task «$name» completato insieme a 1 dipendenza"
      case many => s"Task «$name» completato insieme a $many dipendenze"
    val closed = (manufacturingCompleted, orderCompleted) match
      case (_, Some(number)) => s": completati anche la lavorazione e l'ordine $number"
      case (true, None) => ": completata anche la lavorazione"
      case (false, None) => ""
    task + closed

  /**
   * Message of the (danger) dialog that completes the whole manufacturing, naming its `openTasks` (names) that will be closed with it and, when it is
   * the last open manufacturing of its order, the order (`completesOrder`, its number) that will be completed too.
   */
  def completeManufacturingMessage(openTasks: List[String], completesOrder: Option[String]): String =
    val closing = openTasks match
      case Nil => "Tutti i task sono già completati: la lavorazione sarà segnata come completata."
      case single :: Nil => s"Verrà segnato come completato anche 1 task ancora aperto: $single."
      case many => s"Verranno segnati come completati anche ${many.size} task ancora aperti: ${many.mkString(", ")}."
    closing + completesOrder.fold("")(number => s" È l'ultima lavorazione aperta: anche l'ordine $number sarà completato.")
end ManufacturingCompletion
