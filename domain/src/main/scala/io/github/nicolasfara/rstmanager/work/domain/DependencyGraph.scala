package io.github.nicolasfara.rstmanager.work.domain

import scala.annotation.tailrec

import scalax.collection.edges.DiEdge
import scalax.collection.immutable.Graph

/**
 * Operations shared by the dependency graphs of the work context: the task graph of a manufacturing
 * ([[io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingDependencies]]) and the manufacturing graph of an order
 * ([[io.github.nicolasfara.rstmanager.work.domain.order.OrderDependencies]]).
 *
 * An edge `node -> prerequisite` says that `node` depends on `prerequisite`. Only nodes taking part in an edge belong to the graph.
 */
private[domain] object DependencyGraph:
  /** A dependency graph over nodes of type `A`. */
  type Of[A] = Graph[A, DiEdge[A]]

  /** The graph made of `edges`. */
  def of[A](edges: Iterable[DiEdge[A]]): Of[A] = Graph.from(edges)

  /** The graph made of the directed `(node, prerequisite)` pairs. */
  def fromEdgePairs[A](pairs: List[(A, A)]): Of[A] = Graph.from(pairs.map((node, prerequisite) => DiEdge(node, prerequisite)))

  /** The graph with an edge from `node` to each of `dependsOn`. */
  def addDependencies[A](graph: Of[A], node: A, dependsOn: Set[A]): Of[A] = graph ++ dependsOn.map(prerequisite => DiEdge(node, prerequisite))

  /** The graph without `node` and its edges. */
  def remove[A](graph: Of[A], node: A): Of[A] = graph - node

  /** The directed edges as `(node, prerequisite)` pairs. */
  def toEdgePairs[A](graph: Of[A]): List[(A, A)] = graph.edges.toList.map(edge => (edge.outer.source, edge.outer.target))

  /** The direct prerequisites of `node`; none when it takes part in no edge. */
  def dependenciesOf[A](graph: Of[A], node: A): Set[A] = graph.find(node).map(_.diSuccessors.map(_.outer).toSet).getOrElse(Set.empty)

  /** Every prerequisite of `node`, direct or transitive, never `node` itself. Total even on a cyclic graph: each node is visited once. */
  def transitiveDependenciesOf[A](graph: Of[A], node: A): Set[A] =
    @tailrec
    def visit(frontier: Set[A], seen: Set[A]): Set[A] =
      val next = frontier.flatMap(dependenciesOf(graph, _)).diff(seen)
      if next.isEmpty then seen else visit(next, seen ++ next)
    visit(Set(node), Set.empty) - node

  /** Every node taking part in an edge. */
  def nodes[A](graph: Of[A]): Set[A] = graph.nodes.map(_.outer).toSet

  /** Whether the graph contains at least one cycle. */
  def hasCycle[A](graph: Of[A]): Boolean = graph.isCyclic

  /** A topological order of the nodes (dependents before their prerequisites), or the candidate nodes of a cycle preventing it. */
  def sort[A](graph: Of[A]): Either[Set[A], List[A]] =
    graph.topologicalSort.left.map(_.candidateCycleNodes.map(_.outer)).map(_.map(_.outer).toList)
end DependencyGraph
