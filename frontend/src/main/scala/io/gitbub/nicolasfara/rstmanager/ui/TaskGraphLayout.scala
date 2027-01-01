package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.annotation.tailrec

import io.github.nicolasfara.rstmanager.api.Dtos.{ ScheduledTaskDto, TaskDependencyDto }

import io.gitbub.nicolasfara.rstmanager.Equality.given

/**
 * Pure (DOM-free) layout of the task dependency graph of one manufacturing, drawn by [[TaskGraph]].
 *
 * The dependencies of a manufacturing reference CATALOG task ids (`ScheduledTaskDto.taskId`), so they are mapped onto the scheduled tasks here. Each
 * task gets a level = the length of the longest dependency path from a root (a task without dependencies), so every edge goes from a lower to a
 * higher column. The backend rejects cycles; should one slip through anyway, its levels are bounded and the layout still terminates.
 */
object TaskGraphLayout:

  /** A dependency edge between two scheduled tasks (scheduled ids): `to` depends on `from`, so `from` must be completed first. */
  final case class Edge(from: UUID, to: UUID) derives CanEqual

  /**
   * The graph laid out: `levels` are the columns, left to right, each in the original task order; `edges` the dependency arrows; `dependsOn` the
   * direct prerequisites of each scheduled task (by scheduled id).
   */
  final case class Layout(levels: List[List[ScheduledTaskDto]], edges: List[Edge], dependsOn: Map[UUID, List[ScheduledTaskDto]]):

    /** Every task in topological order: column by column, each column in task order. */
    def ordered: List[ScheduledTaskDto] = levels.flatten

    /** The tasks `task` directly depends on. */
    def dependenciesOf(task: ScheduledTaskDto): List[ScheduledTaskDto] = dependsOn.getOrElse(task.id, Nil)

    /** The tasks `task` directly depends on that are not completed yet. */
    def openDependenciesOf(task: ScheduledTaskDto): List[ScheduledTaskDto] = dependenciesOf(task).filterNot(isCompleted)

    /**
     * Every task `task` depends on, directly or transitively, that is not completed yet, in topological order: the ones completed with it. The walk
     * goes through completed tasks too (an open task behind a completed one is still a prerequisite) and visits each task once, so a cycle ends.
     */
    def openAncestorsOf(task: ScheduledTaskDto): List[ScheduledTaskDto] =
      @tailrec
      def reach(frontier: List[ScheduledTaskDto], seen: Set[UUID]): Set[UUID] = frontier match
        case Nil => seen
        case next :: rest if seen.contains(next.id) => reach(rest, seen)
        case next :: rest => reach(dependenciesOf(next) ++ rest, seen + next.id)
      val ancestors = reach(dependenciesOf(task), Set(task.id)) - task.id
      ordered.filter(candidate => ancestors.contains(candidate.id) && !isCompleted(candidate))
  end Layout

  def isCompleted(task: ScheduledTaskDto): Boolean = task.status == "completed"

  /** Lays out `tasks` in columns by topological level, following the catalog-id `dependencies` of their manufacturing. */
  def layout(tasks: List[ScheduledTaskDto], dependencies: List[TaskDependencyDto]): Layout =
    val byCatalogId: Map[UUID, List[ScheduledTaskDto]] = tasks.groupBy(_.taskId)
    val prerequisites: Map[UUID, List[ScheduledTaskDto]] =
      tasks.map { task =>
        val catalogIds = dependencies.filter(_.taskId == task.taskId).flatMap(_.dependsOn).distinct
        task.id -> catalogIds.flatMap(id => byCatalogId.getOrElse(id, Nil)).filterNot(_.id == task.id).distinctBy(_.id)
      }.toMap
    // Longest path by relaxation: at most one pass per task on an acyclic graph; the cap keeps a cycle bounded.
    val maxLevel = (tasks.size - 1).max(0)
    val levelOf: Map[UUID, Int] =
      tasks.indices.foldLeft(tasks.map(_.id -> 0).toMap) { (current, _) =>
        tasks.map { task =>
          task.id -> prerequisites.getOrElse(task.id, Nil).map(p => current.getOrElse(p.id, 0) + 1).maxOption.getOrElse(0).min(maxLevel)
        }.toMap
      }
    val levels = (0 to maxLevel).toList.map(level => tasks.filter(task => levelOf.getOrElse(task.id, 0) == level)).filter(_.nonEmpty)
    val edges = tasks.flatMap(task => prerequisites.getOrElse(task.id, Nil).map(p => Edge(p.id, task.id)))
    Layout(levels, edges, prerequisites)
  end layout
end TaskGraphLayout
