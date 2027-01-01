package io.gitbub.nicolasfara.rstmanager.ui

import java.util.UUID

import scala.collection.mutable

import io.github.nicolasfara.rstmanager.api.Dtos.ScheduledTaskDto

import com.raquo.laminar.api.L.*
import io.gitbub.nicolasfara.rstmanager.ui.TaskGraphLayout.{ Edge, Layout }
import org.scalajs.dom

/**
 * The task dependency graph of a manufacturing (laid out by [[TaskGraphLayout]]). From `md` up: one column per topological level, the task cards
 * stacked in it, and the dependency arrows drawn by an absolute `<svg>` overlay measured after mount and again on every window resize. Hovering (or
 * focusing into) a card accents the arrows coming into it from tasks not completed yet: what still blocks it. Below `md`: a list in topological
 * order, each card followed by its "Dipende da" chips, without arrows.
 */
object TaskGraph:

  /** A measured arrow: its curve and its head (SVG path data), from a task to the task depending on it. */
  private final case class Arrow(edge: Edge, curve: String, head: String) derives CanEqual

  /** Width of the gap between two columns, where the arrows run (Tailwind `gap-x-12`). */
  private val columnGapCls = "gap-x-12"

  /** `focusin` / `focusout`, which bubble (unlike `focus` / `blur`): the card's buttons highlight it too. */
  private val onFocusIn = eventProp[dom.FocusEvent]("focusin")
  private val onFocusOut = eventProp[dom.FocusEvent]("focusout")

  /** `card` renders one task (the same function for both layouts); `nameOf` names a task in the "Dipende da" chips. */
  def apply(layout: Layout, card: ScheduledTaskDto => HtmlElement, nameOf: ScheduledTaskDto => String): HtmlElement =
    div(columns(layout, card), list(layout, card, nameOf))

  private def columns(layout: Layout, card: ScheduledTaskDto => HtmlElement): HtmlElement =
    val tasksById: Map[UUID, ScheduledTaskDto] = layout.ordered.map(task => task.id -> task).toMap
    val highlighted = Var(Option.empty[UUID])
    val arrows = Var(List.empty[Arrow])
    val boxes = mutable.Map.empty[UUID, HtmlElement]

    def box(task: ScheduledTaskDto): HtmlElement =
      val element = div(
        cls := "w-60",
        onMouseEnter --> (_ => highlighted.set(Some(task.id))),
        onMouseLeave --> (_ => highlighted.set(None)),
        onFocusIn --> (_ => highlighted.set(Some(task.id))),
        onFocusOut --> (_ => highlighted.set(None)),
        card(task),
      )
      boxes(task.id) = element
      element

    val canvas = div(
      cls := s"relative inline-flex min-w-full items-start $columnGapCls p-1",
      layout.levels.zipWithIndex.map { (level, index) =>
        div(
          cls := "flex shrink-0 flex-col gap-3",
          div(cls := Components.subheadingCls, s"Fase ${index + 1}"),
          level.map(box),
        )
      },
    )

    /** Measures the cards against the canvas and recomputes the arrows; none while the canvas is hidden (below `md`). */
    def measure(): Unit =
      val origin = canvas.ref.getBoundingClientRect()
      if origin.width <= 0 then arrows.set(Nil)
      else
        arrows.set(layout.edges.flatMap { edge =>
          for
            from <- boxes.get(edge.from)
            to <- boxes.get(edge.to)
          yield
            val a = from.ref.getBoundingClientRect()
            val b = to.ref.getBoundingClientRect()
            val (x1, y1) = (a.right - origin.left, a.top + a.height / 2 - origin.top)
            val (x2, y2) = (b.left - origin.left, b.top + b.height / 2 - origin.top)
            val bend = math.max(24.0, (x2 - x1) / 2)
            val tip = x2 - 2
            Arrow(
              edge,
              f"M $x1%.1f $y1%.1f C ${x1 + bend}%.1f $y1%.1f, ${tip - bend}%.1f $y2%.1f, ${tip - 6}%.1f $y2%.1f",
              f"M $tip%.1f $y2%.1f L ${tip - 8}%.1f ${y2 - 4.5}%.1f L ${tip - 8}%.1f ${y2 + 4.5}%.1f Z",
            )
        })
    end measure

    def measureNextFrame(): Unit =
      val _ = dom.window.requestAnimationFrame(_ => measure())

    def arrowClasses(arrow: Arrow, focus: Option[UUID]): (String, String) =
      val sourceOpen = tasksById.get(arrow.edge.from).exists(task => !TaskGraphLayout.isCompleted(task))
      if sourceOpen && focus.contains(arrow.edge.to) then ("stroke-amber-500", "fill-amber-500")
      else if sourceOpen then ("stroke-slate-400", "fill-slate-400")
      else ("stroke-emerald-300", "fill-emerald-300")

    val overlay = svg.svg(
      svg.cls := "pointer-events-none absolute inset-0 h-full w-full overflow-visible",
      aria.hidden := true,
      children <-- arrows.signal.combineWith(highlighted.signal).map { (all, focus) =>
        // Accented arrows last, so they are drawn above the others.
        all.sortBy(arrow => arrowClasses(arrow, focus)._1 == "stroke-amber-500").flatMap { arrow =>
          val (strokeCls, fillCls) = arrowClasses(arrow, focus)
          val accented = strokeCls == "stroke-amber-500"
          List(
            svg.path(
              svg.d := arrow.curve,
              svg.fill := "none",
              svg.cls := strokeCls,
              svg.strokeWidth := (if accented then "2.5" else "1.5"),
            ),
            svg.path(svg.d := arrow.head, svg.cls := fillCls),
          )
        }
      },
    )

    div(
      cls := "hidden overflow-x-auto pb-2 md:block",
      canvas.amend(
        overlay,
        // Measured once the browser has laid the page out.
        onMountCallback(_ => measureNextFrame()),
        windowEvents(_.onResize) --> (_ => measure()),
      ),
    )
  end columns

  /** Below `md`: the tasks in topological order, each followed by the chips of the tasks it depends on (✓ when completed). */
  private def list(layout: Layout, card: ScheduledTaskDto => HtmlElement, nameOf: ScheduledTaskDto => String): HtmlElement =
    ol(
      cls := "space-y-3 md:hidden",
      layout.ordered.map { task =>
        val dependencies = layout.dependenciesOf(task)
        li(
          cls := "space-y-1.5",
          card(task),
          if dependencies.isEmpty then emptyNode
          else
            div(
              cls := "flex flex-wrap items-center gap-1.5 pl-1 text-xs text-slate-500",
              span("Dipende da:"),
              dependencies.map { dependency =>
                if TaskGraphLayout.isCompleted(dependency) then
                  Components.badge(s"✓ ${nameOf(dependency)}", "bg-emerald-50 text-emerald-700 border-emerald-200")
                else Components.badge(nameOf(dependency), "bg-amber-50 text-amber-800 border-amber-200")
              },
            ),
        )
      },
    )
end TaskGraph
