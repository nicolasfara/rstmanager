package io.github.nicolasfara.rstmanager.work.domain.manufacturing

import io.github.nicolasfara.rstmanager.work.domain.DependencyGraph
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingDependencyError.CycleDetected
import io.github.nicolasfara.rstmanager.work.domain.task.TaskId

import scalax.collection.edges.DiEdge
import scalax.collection.immutable.Graph

/** Errors returned when operating on a manufacturing dependency graph. */
enum ManufacturingDependencyError derives CanEqual:
  case CycleDetected(cyclePath: Set[TaskId])

/** Directed graph describing ordering constraints between tasks in a manufacturing. */
opaque type ManufacturingDependencies = Graph[TaskId, DiEdge[TaskId]]

object ManufacturingDependencies:
  /** Creates a dependency graph from a sequence of directed edges. */
  def apply(edges: DiEdge[TaskId]*): ManufacturingDependencies = DependencyGraph.of(edges)

  /** Rebuilds a dependency graph from directed `(source, target)` edge pairs. Used to persist and restore the graph. */
  def fromEdgePairs(pairs: List[(TaskId, TaskId)]): ManufacturingDependencies = DependencyGraph.fromEdgePairs(pairs)

  extension (md: ManufacturingDependencies)
    /**
     * Adds dependency edges for a task.
     *
     * @param task
     *   Task that depends on the provided predecessors.
     * @param dependsOn
     *   Tasks that must be completed before `task`.
     */
    def addTaskDependencies(task: TaskId, dependsOn: Set[TaskId]): ManufacturingDependencies = DependencyGraph.addDependencies(md, task, dependsOn)

    /** Removes a task and all related dependency edges. */
    def removeTask(task: TaskId): ManufacturingDependencies = DependencyGraph.remove(md, task)

    /** Returns the directed dependency edges as `(source, target)` pairs. Used to persist and restore the graph. */
    def toEdgePairs: List[(TaskId, TaskId)] = DependencyGraph.toEdgePairs(md)

    /** Returns the direct prerequisites of a task, or an empty set when the task has no registered dependencies. */
    def dependenciesOf(task: TaskId): Set[TaskId] = DependencyGraph.dependenciesOf(md, task)

    /**
     * Returns every prerequisite of a task, direct or transitive (the prerequisites of its prerequisites, and so on), never the task itself. Total
     * even on a cyclic graph: each task is visited once.
     */
    def transitiveDependenciesOf(task: TaskId): Set[TaskId] = DependencyGraph.transitiveDependenciesOf(md, task)

    /** Returns `true` when the dependency graph contains at least one cycle. */
    def hasCycle: Boolean = DependencyGraph.hasCycle(md)

    /**
     * Produces a topological ordering for the tasks when the graph is acyclic.
     *
     * Returns `ManufacturingDependencyError.CycleDetected` when a cycle prevents sorting.
     */
    def sort: Either[ManufacturingDependencyError, List[TaskId]] = DependencyGraph.sort(md).left.map(CycleDetected(_))
  end extension
end ManufacturingDependencies
