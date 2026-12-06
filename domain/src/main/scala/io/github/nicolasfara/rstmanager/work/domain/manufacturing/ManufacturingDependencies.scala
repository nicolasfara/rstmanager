package io.github.nicolasfara.rstmanager.work.domain.manufacturing

import scala.annotation.tailrec

import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingDependencyError.CycleDetected
import io.github.nicolasfara.rstmanager.work.domain.task.TaskId

import scalax.collection.edges.{ DiEdge, DiEdgeImplicits }
import scalax.collection.immutable.Graph

/** Errors returned when operating on a manufacturing dependency graph. */
enum ManufacturingDependencyError derives CanEqual:
  case CycleDetected(cyclePath: Set[TaskId])

/** Directed graph describing ordering constraints between tasks in a manufacturing. */
opaque type ManufacturingDependencies = Graph[TaskId, DiEdge[TaskId]]

object ManufacturingDependencies:
  /** Creates a dependency graph from a sequence of directed edges. */
  def apply(edges: DiEdge[TaskId]*): ManufacturingDependencies = Graph.from(edges)

  /** Rebuilds a dependency graph from directed `(source, target)` edge pairs. Used to persist and restore the graph. */
  def fromEdgePairs(pairs: List[(TaskId, TaskId)]): ManufacturingDependencies =
    Graph.from(pairs.map((source, target) => DiEdge(source, target)))

  extension (md: ManufacturingDependencies)
    /**
     * Adds dependency edges for a task.
     *
     * @param task
     *   Task that depends on the provided predecessors.
     * @param dependsOn
     *   Tasks that must be completed before `task`.
     */
    def addTaskDependencies(task: TaskId, dependsOn: Set[TaskId]): ManufacturingDependencies =
      val newEdges = dependsOn.map(dep => DiEdge(task, dep))
      md ++ newEdges

    /** Removes a task and all related dependency edges. */
    def removeTask(task: TaskId): ManufacturingDependencies = md - task

    /** Returns the directed dependency edges as `(source, target)` pairs. Used to persist and restore the graph. */
    def toEdgePairs: List[(TaskId, TaskId)] =
      md.edges.toList.map(edge => (edge.outer.source, edge.outer.target))

    /** Returns the direct prerequisites of a task, or an empty set when the task has no registered dependencies. */
    def dependenciesOf(task: TaskId): Set[TaskId] =
      md.find(task).map(_.diSuccessors.map(_.outer).toSet).getOrElse(Set.empty)

    /**
     * Returns every prerequisite of a task, direct or transitive (the prerequisites of its prerequisites, and so on), never the task itself. Total
     * even on a cyclic graph: each task is visited once.
     */
    def transitiveDependenciesOf(task: TaskId): Set[TaskId] =
      @tailrec
      def visit(frontier: Set[TaskId], seen: Set[TaskId]): Set[TaskId] =
        val next = frontier.flatMap(dependenciesOf).diff(seen)
        if next.isEmpty then seen else visit(next, seen ++ next)
      visit(Set(task), Set.empty) - task

    /** Returns `true` when the dependency graph contains at least one cycle. */
    def hasCycle: Boolean = md.isCyclic

    /**
     * Produces a topological ordering for the tasks when the graph is acyclic.
     *
     * Returns `ManufacturingDependencyError.CycleDetected` when a cycle prevents sorting.
     */
    def sort: Either[ManufacturingDependencyError, List[TaskId]] =
      md.topologicalSort.left
        .map(error => CycleDetected(error.candidateCycleNodes.map(_.outer)))
        .map(_.map(_.outer).toList)
  end extension
end ManufacturingDependencies
