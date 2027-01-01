package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import io.github.nicolasfara.rstmanager.api.Dtos.{ ScheduledTaskDto, TaskDependencyDto }

import io.gitbub.nicolasfara.rstmanager.Equality.given
import org.scalatest.funsuite.AnyFunSuite
import org.scalatest.matchers.should.Matchers

import TaskGraphLayout.*

/** Unit tests for the layered layout of a manufacturing's task dependency graph. */
final class TaskGraphLayoutSpec extends AnyFunSuite with Matchers:

  private def id(n: Int): UUID = UUID.fromString(f"00000000-0000-0000-0000-$n%012d").nn

  /** Scheduled task `n` of catalog task `100 + n`. */
  private def task(n: Int, status: String): ScheduledTaskDto =
    ScheduledTaskDto(id(n), id(100 + n), status, 60, None, None)

  private def task(n: Int): ScheduledTaskDto = task(n, "pending")

  /** `n` depends on `on` (catalog ids, as the backend sends them). */
  private def dep(n: Int, on: Int*): TaskDependencyDto = TaskDependencyDto(id(100 + n), on.toList.map(o => id(100 + o)))

  private def ids(levels: List[List[ScheduledTaskDto]]): List[List[UUID]] = levels.map(_.map(_.id))

  test("tasks without dependencies share the first level, in task order"):
    val tasks = List(task(2), task(1))
    ids(layout(tasks, Nil).levels) shouldBe List(List(id(2), id(1)))
    layout(tasks, Nil).edges shouldBe empty

  test("an empty manufacturing has no levels"):
    layout(Nil, Nil).levels shouldBe empty

  test("a diamond puts the join on the third level"):
    val tasks = List(task(1), task(2), task(3), task(4))
    val result = layout(tasks, List(dep(2, 1), dep(3, 1), dep(4, 2, 3)))
    ids(result.levels) shouldBe List(List(id(1)), List(id(2), id(3)), List(id(4)))
    result.edges should contain theSameElementsAs List(Edge(id(1), id(2)), Edge(id(1), id(3)), Edge(id(2), id(4)), Edge(id(3), id(4)))

  test("the level is the longest path from a root, not the shortest"):
    // 1 -> 2 -> 3, and 1 -> 3 directly: 3 still goes after 2.
    val tasks = List(task(1), task(2), task(3))
    ids(layout(tasks, List(dep(2, 1), dep(3, 1, 2))).levels) shouldBe List(List(id(1)), List(id(2)), List(id(3)))

  test("dependencies are mapped from catalog ids to scheduled tasks"):
    val result = layout(List(task(1), task(2)), List(dep(2, 1)))
    result.dependenciesOf(task(2)).map(_.id) shouldBe List(id(1))
    result.dependenciesOf(task(1)) shouldBe empty

  test("dependencies on tasks missing from the manufacturing are ignored"):
    val result = layout(List(task(1)), List(dep(1, 9)))
    ids(result.levels) shouldBe List(List(id(1)))
    result.edges shouldBe empty

  test("open dependencies leave out the completed ones"):
    val tasks = List(task(1, "completed"), task(2, "in_progress"), task(3))
    val result = layout(tasks, List(dep(3, 1, 2)))
    result.openDependenciesOf(tasks(2)).map(_.id) shouldBe List(id(2))

  test("open ancestors follow a chain transitively, in topological order"):
    val tasks = List(task(3), task(2), task(1))
    val result = layout(tasks, List(dep(3, 2), dep(2, 1)))
    result.openAncestorsOf(task(3)).map(_.id) shouldBe List(id(1), id(2))
    result.openAncestorsOf(task(1)) shouldBe empty

  test("open ancestors of a diamond list the shared root once"):
    val tasks = List(task(1), task(2), task(3), task(4))
    val result = layout(tasks, List(dep(2, 1), dep(3, 1), dep(4, 2, 3)))
    result.openAncestorsOf(task(4)).map(_.id) shouldBe List(id(1), id(2), id(3))

  test("open ancestors go through a completed task to the open ones behind it"):
    // 1 (open) <- 2 (completed) <- 3: completing 3 still needs 1.
    val tasks = List(task(1), task(2, "completed"), task(3))
    val result = layout(tasks, List(dep(2, 1), dep(3, 2)))
    result.openAncestorsOf(tasks(2)).map(_.id) shouldBe List(id(1))

  test("open ancestors leave out unrelated tasks and dependents"):
    val tasks = List(task(1), task(2), task(3), task(4))
    val result = layout(tasks, List(dep(2, 1), dep(3, 2)))
    result.openAncestorsOf(task(2)).map(_.id) shouldBe List(id(1))

  test("open ancestors terminate on a cycle and leave out the task itself"):
    val tasks = List(task(1), task(2), task(3))
    val result = layout(tasks, List(dep(1, 3), dep(2, 1), dep(3, 2)))
    result.openAncestorsOf(task(3)).map(_.id) should contain theSameElementsAs List(id(1), id(2))

  test("the topological order follows the levels"):
    val tasks = List(task(3), task(2), task(1))
    layout(tasks, List(dep(3, 2), dep(2, 1))).ordered.map(_.id) shouldBe List(id(1), id(2), id(3))

  test("a cycle still yields a bounded layout with every task"):
    val tasks = List(task(1), task(2))
    val result = layout(tasks, List(dep(1, 2), dep(2, 1)))
    result.ordered.map(_.id) should contain theSameElementsAs List(id(1), id(2))
end TaskGraphLayoutSpec
