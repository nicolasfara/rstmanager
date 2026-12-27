package io.github.nicolasfara.rstmanager.planning

import java.time.{ LocalDate, ZonedDateTime }

import scala.annotation.tailrec

import io.github.nicolasfara.rstmanager.hr.domain.{ DailyHours, Employee, EmployeeId, VacationOverride, WorkingDayOverride }
import io.github.nicolasfara.rstmanager.hr.domain.calendar.CompanyCalendar
import io.github.nicolasfara.rstmanager.time.DateTimes.*
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.ManufacturingDependencyError.CycleDetected
import io.github.nicolasfara.rstmanager.work.domain.manufacturing.scheduled.{ ScheduledManufacturing, ScheduledManufacturingId }
import io.github.nicolasfara.rstmanager.work.domain.order.{ Order, OrderDependencies, OrderDependencyError, OrderId }
import io.github.nicolasfara.rstmanager.work.domain.order.Order.InProgressOrder
import io.github.nicolasfara.rstmanager.work.domain.task.{ TaskDuration, TaskId }
import io.github.nicolasfara.rstmanager.work.domain.task.scheduled.{ ScheduledTask, ScheduledTaskId }

import cats.data.NonEmptyList
import cats.syntax.all.*

/**
 * Facts produced by one scheduling run.
 *
 * The outcome is pure planner output: it carries the day-by-day task slices plus the delays, unplanned orders, and warnings derived from the same
 * run. It is meant to be recorded on the [[Planning]] aggregate, which derives the final [[PlanningResult]] from these accepted facts.
 */
final case class SchedulingOutcome(
    slices: List[ScheduledTaskSlice],
    delayedOrders: List[DelayedOrder],
    delayedManufacturings: List[DelayedManufacturing],
    unplannedOrders: List[UnplannedOrder],
    warnings: List[PlanningWarning],
)

/**
 * Domain service computing when each task must be performed from a starting day onward.
 *
 * The scheduler combines work demand with HR capacity:
 *   - production days are the working days of the [[io.github.nicolasfara.rstmanager.hr.domain.calendar.CompanyCalendar]] (Monday to Friday, minus
 *     company closures) on or after `PlanningRequest.startOn`; a closure wins over any working-day override of an employee;
 *   - each employee contributes, for every production day, the hours of [[io.github.nicolasfara.rstmanager.hr.domain.Employee.hoursOn]]: the daily
 *     hours derived from the weekly budget and calendar overrides, none when the contract is not active on that day;
 *   - when a production day is the same calendar day as `PlanningRequest.requestedOn`, capacity for that day is additionally capped to the working
 *     hours still remaining in the 09:00-18:00 workday (with its 13:00-14:00 lunch break), so a plan requested late in the day does not assume a full
 *     day is still available;
 *   - orders are visited in [[PlanningPriorityPolicy]] sequence, so urgent and earlier-due orders consume capacity first;
 *   - each order is planned atomically: if any of its remaining work cannot be placed, no capacity is consumed for that order and it is returned as
 *     an [[UnplannedOrder]];
 *   - inside an order, manufacturings are visited in dependency order, and among the ones whose prerequisites are planned the earliest completion
 *     date goes first, whether or not the manufacturing takes part in the dependency graph; a dependent manufacturing may start only on the next
 *     usable production day after its prerequisites finish;
 *   - inside a manufacturing, tasks are visited in dependency order and a dependent task may start only on the next usable production day after all
 *     its prerequisites are fully scheduled;
 *   - each task is atomic with respect to the workforce: it is assigned to exactly one employee, never shared among several; a task requiring more
 *     hours than one day offers is split into multiple [[ScheduledTaskSlice]] values over that employee's future production days.
 *
 * The algorithm is greedy and deterministic. There is no business end date: allocation stops only when work is complete or when the known workforce
 * proves that no future positive-capacity production day exists.
 */
object SchedulingService:
  /**
   * Computes the schedule for a planning request.
   *
   * @param request
   *   Planning request selecting the start day and the orders to plan.
   * @param orders
   *   Candidate orders; only in-progress orders listed in `request.openOrderIds` are planned.
   * @param employees
   *   Workforce providing daily capacity from the request start onward.
   * @param calendar
   *   Company calendar deciding which days are working days.
   * @return
   *   The computed [[SchedulingOutcome]]. Planning always succeeds: work that cannot be placed is reported as unplanned orders, not as an error.
   */
  def computeSchedule(request: PlanningRequest, orders: List[Order], employees: List[Employee], calendar: CompanyCalendar): SchedulingOutcome =
    val startOn = startOfDay(request.startOn)
    val requestedIds = request.openOrderIds.toSet
    val openOrders = PlanningPriorityPolicy.sortOpenOrders(orders).filter(order => requestedIds.contains(order.data.id))
    val initialState = PlannerState.empty(startOn, request.requestedOn, calendar)
    val workforce = Workforce.of(employees, calendar)

    val (planned, unplanned) = openOrders.foldLeft((initialState, Vector.empty[UnplannedOrder])) { case ((state, unplannedOrders), order) =>
      planOrder(state, order, workforce) match
        case Right(updatedState) => (updatedState, unplannedOrders)
        case Left(unplannedOrder) => (state, unplannedOrders :+ unplannedOrder)
    }

    val unplannedOrderIds = unplanned.map(_.orderId).toSet
    val plannedOrders = openOrders.filterNot(order => unplannedOrderIds.contains(order.data.id))

    SchedulingOutcome(
      planned.slices.toList,
      orderDelays(plannedOrders, planned.slices),
      manufacturingDelays(plannedOrders, planned.slices),
      unplanned.toList,
      skippedOrderWarnings(request, openOrders),
    )
  end computeSchedule

  /**
   * Returns the daily capacity ([[io.github.nicolasfara.rstmanager.hr.domain.Employee.hoursOn]]) of every employee available on the given day,
   * excluding zero-hour days: on a day that is not a working day of `calendar` nobody is available.
   *
   * When `day` is the same calendar day as `now`, each employee's hours are capped to the working time still remaining in the standard 09:00-18:00
   * workday (with its 13:00-14:00 lunch break), so capacity reflects what is actually left of the day rather than the full budgeted amount.
   */
  private def dailyCapacity(
      day: ZonedDateTime,
      employees: List[Employee],
      now: ZonedDateTime,
      calendar: CompanyCalendar,
  ): Map[EmployeeId, DailyHours] =
    val cap = remainingWorkingHoursToday(day, now)
    employees.view
      .map(employee => employee.id -> capHours(employee.hoursOn(day.toLocalDate, calendar), cap))
      .filter { case (_, hours) => hours.value > 0 }
      .toMap

  private def startOfDay(day: ZonedDateTime): ZonedDateTime = day.startOfDay

  private def nextDay(day: ZonedDateTime): ZonedDateTime = startOfDay(day.plusDays(1).nn)

  /** Start of the calendar day `date` in the time zone of `reference`, i.e. the zone the planning request works in. */
  private def atStartOfDay(date: LocalDate, reference: ZonedDateTime): ZonedDateTime = date.atStartOfDay(reference.getZone).nn

  private val workdayStartMinute = 9 * 60
  private val lunchBreakStartMinute = 13 * 60
  private val lunchBreakEndMinute = 14 * 60
  private val workdayEndMinute = 18 * 60
  private val workdayMinutes = (lunchBreakStartMinute - workdayStartMinute) + (workdayEndMinute - lunchBreakEndMinute)

  /**
   * Returns the working hours left in the standard workday, or `None` when `day` is not `now`'s calendar day and therefore needs no cap.
   *
   * Time already spent during the 13:00-14:00 lunch break does not count against the remaining hours: at 13:30 as much as at 14:00, four working
   * hours are still left.
   */
  private def remainingWorkingHoursToday(day: ZonedDateTime, now: ZonedDateTime): Option[Int] =
    if !startOfDay(day).isEqual(startOfDay(now)) then None
    else
      val elapsedMinutes = now.minuteOfDay match
        case m if m <= workdayStartMinute => 0
        case m if m <= lunchBreakStartMinute => m - workdayStartMinute
        case m if m <= lunchBreakEndMinute => lunchBreakStartMinute - workdayStartMinute
        case m if m <= workdayEndMinute => (lunchBreakStartMinute - workdayStartMinute) + (m - lunchBreakEndMinute)
        case _ => workdayMinutes
      Some((workdayMinutes - elapsedMinutes) / 60)

  private def capHours(hours: DailyHours, cap: Option[Int]): DailyHours =
    cap.fold(hours)(remaining => DailyHours.applyUnsafe(math.max(0, math.min(hours.value, remaining))))

  private def maxDate(first: ZonedDateTime, second: ZonedDateTime): ZonedDateTime =
    if first.isAfter(second) then first else second

  private def minDate(first: ZonedDateTime, second: ZonedDateTime): ZonedDateTime =
    if first.isBefore(second) then first else second

  /**
   * Mutable-free planner state threaded through successful allocations.
   *
   * `days`, `base`, and `remaining` share indexes. The vectors grow only when an allocation needs another future positive-capacity production day.
   */
  private final case class PlannerState(
      days: Vector[ZonedDateTime],
      base: Vector[Map[EmployeeId, DailyHours]],
      // `remaining` holds the still-allocatable minutes per employee for each day (day capacity in hours × 60, decremented as slices are placed).
      remaining: Vector[Map[EmployeeId, Int]],
      slices: Vector[ScheduledTaskSlice],
      nextSearchFrom: ZonedDateTime,
      now: ZonedDateTime,
      calendar: CompanyCalendar,
  )

  private object PlannerState:
    def empty(startOn: ZonedDateTime, now: ZonedDateTime, calendar: CompanyCalendar): PlannerState =
      PlannerState(Vector.empty, Vector.empty, Vector.empty, Vector.empty, startOn, now, calendar)

  /**
   * How far in the future an employee may still have capacity, computed once per run: without end (a positive weekly default and an open-ended
   * contract), up to a last day (the end of a fixed-term contract, or the last positive working-day override of an employee without a weekly
   * default), or never.
   */
  private enum CapacityHorizon derives CanEqual:
    case Unbounded
    case Until(lastDay: LocalDate)
    case Never

    /** Whether no day after `day` can give the employee any capacity. */
    def exhaustedAfter(day: ZonedDateTime): Boolean = this match
      case Unbounded => false
      case Until(lastDay) => !day.toLocalDate.isBefore(lastDay)
      case Never => true

  /** An employee taking part in a run, with its [[CapacityHorizon]]. */
  private final case class Worker(employee: Employee, horizon: CapacityHorizon)

  /**
   * The workforce of a run: the employees sorted once by id (the deterministic order in which an allocation tries them), and the same employees with
   * their capacity horizons.
   */
  private final case class Workforce(employees: List[Employee], workers: List[Worker])

  private object Workforce:
    def of(employees: List[Employee], calendar: CompanyCalendar): Workforce =
      val sorted = employees.sortBy(_.id.toString)
      Workforce(sorted, sorted.map(employee => Worker(employee, capacityHorizon(employee, calendar))))

  /**
   * The [[CapacityHorizon]] of `employee`, consistent with [[nextCapacityDayForEmployee]]: a positive weekly default gives capacity on every future
   * working day of the contract, so only its end bounds it; without a weekly default only positive working-day overrides that count (on a working day
   * of the contract) give capacity.
   */
  private def capacityHorizon(employee: Employee, calendar: CompanyCalendar): CapacityHorizon =
    if defaultDailyHours(employee) > 0 then employee.contract.endsOn.fold(CapacityHorizon.Unbounded)(CapacityHorizon.Until(_))
    else
      employee.budgetHours.overrides.collect {
        case WorkingDayOverride(hours, _, day) if hours.value > 0 && employee.hoursOn(day, calendar).value > 0 => day
      }
        .reduceOption((first, second) => if first.isAfter(second) then first else second)
        .fold(CapacityHorizon.Never)(CapacityHorizon.Until(_))

  private def planOrder(
      state: PlannerState,
      order: InProgressOrder,
      workforce: Workforce,
  ): Either[UnplannedOrder, PlannerState] =
    val manufacturings = order.data.setOfManufacturing.toList
    val dependencies = order.data.dependencies
    val manufacturingIds = manufacturings.map(_.info.id).toSet

    val missingDependencies = manufacturings.flatMap { manufacturing =>
      dependencies
        .dependenciesOf(manufacturing.info.id)
        .filterNot(manufacturingIds.contains)
        .toList
        .sortBy(_.toString)
        .map { missingDependency =>
          UnplannedTask(manufacturing.info.id, manufacturing.info.tasks.head.id, UnplannedReason.MissingManufacturingDependency(missingDependency))
        }
    }

    val planned = NonEmptyList.fromList(missingDependencies) match
      case Some(blockedTasks) => blockedTasks.asLeft
      case None =>
        dependencies.sort match
          case Left(OrderDependencyError.CycleDetected(cycle)) =>
            val cycleIds = if cycle.nonEmpty then cycle else manufacturingIds
            val cycleTasks = manufacturings
              .filter(manufacturing => cycleIds.contains(manufacturing.info.id))
              .flatMap { manufacturing =>
                manufacturing.info.tasks.toList.map { task =>
                  UnplannedTask(manufacturing.info.id, task.id, UnplannedReason.ManufacturingDependencyCycle(cycleIds))
                }
              }
            NonEmptyList
              .fromList(cycleTasks)
              .getOrElse(
                NonEmptyList
                  .one(
                    UnplannedTask(
                      order.data.setOfManufacturing.head.info.id,
                      order.data.setOfManufacturing.head.info.tasks.head.id,
                      UnplannedReason.ManufacturingDependencyCycle(cycleIds),
                    ),
                  ),
              )
              .asLeft

          case Right(_) =>
            executionOrder(manufacturings, dependencies)
              .foldLeft((state, Map.empty[ScheduledManufacturingId, Int]).asRight[NonEmptyList[UnplannedTask]]) {
                case (Right((currentState, completionIdx)), manufacturing) =>
                  if manufacturing.remainingDuration.value == 0 then
                    // Work already done imposes no scheduling constraint on its dependents.
                    (currentState, completionIdx.updated(manufacturing.info.id, -1)).asRight
                  else
                    val startIdx = dependencies
                      .dependenciesOf(manufacturing.info.id)
                      .foldLeft(0)((idx, dependency) => math.max(idx, completionIdx.getOrElse(dependency, -1) + 1))
                    planManufacturing(currentState, order.data.id, manufacturing, workforce, startIdx).map { (updatedState, lastDayIdx) =>
                      (updatedState, completionIdx.updated(manufacturing.info.id, lastDayIdx))
                    }
                case (left @ Left(_), _) => left
              }
              .map { case (finalState, _) => finalState }

    planned.leftMap(blockedTasks => UnplannedOrder(order.data.id, blockedTasks))
  end planOrder

  /**
   * The order in which the manufacturings of one order are planned: every manufacturing after its prerequisites and, among the ones whose
   * prerequisites are already placed, the earliest completion date first (then the id, for determinism). Manufacturings outside the dependency graph
   * compete on their completion date like every other one, instead of being planned last.
   *
   * The graph is expected acyclic and complete (both are checked before); should a manufacturing never become ready, the rest is appended in its
   * given order, so the function stays total.
   */
  private def executionOrder(manufacturings: List[ScheduledManufacturing], dependencies: OrderDependencies): List[ScheduledManufacturing] =
    val priority = (manufacturing: ScheduledManufacturing) => (manufacturing.info.completionDate.epochMilli, manufacturing.info.id.toString)

    @tailrec
    def loop(
        pending: List[ScheduledManufacturing],
        placed: Set[ScheduledManufacturingId],
        ordered: Vector[ScheduledManufacturing],
    ): List[ScheduledManufacturing] =
      pending.filter(manufacturing => dependencies.dependenciesOf(manufacturing.info.id).subsetOf(placed)).minByOption(priority) match
        case None => (ordered ++ pending).toList
        case Some(next) => loop(pending.filterNot(_.info.id == next.info.id), placed + next.info.id, ordered :+ next)

    loop(manufacturings, Set.empty, Vector.empty)
  end executionOrder

  /**
   * Plans every task of one manufacturing, no earlier than `startIdx` (day index imposed by the manufacturing-level dependencies).
   *
   * Returns the updated state together with the day index on which the manufacturing's scheduled work finishes.
   */
  private def planManufacturing(
      state: PlannerState,
      orderId: OrderId,
      manufacturing: ScheduledManufacturing,
      workforce: Workforce,
      startIdx: Int,
  ): Either[NonEmptyList[UnplannedTask], (PlannerState, Int)] =
    val tasks = manufacturing.info.tasks.toList
    val taskTemplates = tasks.map(_.taskId).toSet
    val missingDependencies = tasks.flatMap { task =>
      manufacturing.info.dependencies
        .dependenciesOf(task.taskId)
        .filterNot(taskTemplates.contains)
        .toList
        .sortBy(_.toString)
        .map { missingDependency =>
          UnplannedTask(manufacturing.info.id, task.id, UnplannedReason.MissingDependency(missingDependency))
        }
    }

    NonEmptyList.fromList(missingDependencies) match
      case Some(blockedTasks) => blockedTasks.asLeft
      case None =>
        manufacturing.info.dependencies.sort match
          case Left(CycleDetected(cycle)) =>
            val cycleTemplates = if cycle.nonEmpty then cycle else tasks.map(_.taskId).toSet
            val cycleTasks = tasks
              .filter(task => cycleTemplates.contains(task.taskId))
              .map(task => UnplannedTask(manufacturing.info.id, task.id, UnplannedReason.DependencyCycle(cycleTemplates)))
            NonEmptyList
              .fromList(cycleTasks)
              .getOrElse(
                NonEmptyList.one(
                  UnplannedTask(manufacturing.info.id, manufacturing.info.tasks.head.id, UnplannedReason.DependencyCycle(cycleTemplates)),
                ),
              )
              .asLeft

          case Right(topologicalOrder) =>
            // `sort` puts dependents before prerequisites because edges point from task to dependency, so execution order is the reverse.
            val executionRank = topologicalOrder.reverse.zipWithIndex.toMap
            val orderedTasks = tasks.zipWithIndex.sortBy { case (task, originalIndex) =>
              (executionRank.getOrElse(task.taskId, Int.MaxValue), originalIndex)
            }
              .map(_._1)

            val planned = orderedTasks.foldLeft(ManufacturingPlan(state, Map.empty, Set.empty, Vector.empty)) { (plan, task) =>
              val dependencies = manufacturing.info.dependencies.dependenciesOf(task.taskId)
              dependencies.find(plan.blocked.contains) match
                case Some(blockedDependency) =>
                  plan.block(manufacturing.info.id, task, UnplannedReason.BlockedByDependency(blockedDependency))
                case None if task.remainingDuration.value == 0 =>
                  plan.markCompleted(task.taskId, dayIndex = -1)
                case None =>
                  val earliestStart = dependencies.foldLeft(startIdx) { (idx, dependency) =>
                    math.max(idx, plan.completionIdx.getOrElse(dependency, -1) + 1)
                  }
                  allocateTask(
                    plan.state,
                    orderId,
                    manufacturing.info.id,
                    task.id,
                    task.remainingDuration.value,
                    earliestStart,
                    workforce,
                    manufacturing.info.preferredEmployeeForTask(task.id),
                  ) match
                    case Right((updatedState, lastDayIdx)) => plan.copy(state = updatedState).markCompleted(task.taskId, lastDayIdx)
                    case Left(reason) => plan.block(manufacturing.info.id, task, reason)
              end match
            }

            val manufacturingCompletionIdx = planned.completionIdx.values.maxOption.getOrElse(startIdx - 1)
            NonEmptyList.fromList(planned.blockedTasks.toList).fold((planned.state, manufacturingCompletionIdx).asRight)(_.asLeft)
    end match
  end planManufacturing

  /**
   * Per-manufacturing planning progress.
   *
   * @param completionIdx
   *   Day index on which all scheduled work for a template task finishes; `-1` marks work already completed before planning.
   * @param blocked
   *   Template tasks that could not be scheduled, blocking their dependents.
   */
  private final case class ManufacturingPlan(
      state: PlannerState,
      completionIdx: Map[TaskId, Int],
      blocked: Set[TaskId],
      blockedTasks: Vector[UnplannedTask],
  ):
    def markCompleted(taskId: TaskId, dayIndex: Int): ManufacturingPlan =
      copy(completionIdx = completionIdx.updated(taskId, math.max(completionIdx.getOrElse(taskId, -1), dayIndex)))

    def block(manufacturingId: ScheduledManufacturingId, task: ScheduledTask, reason: UnplannedReason): ManufacturingPlan =
      copy(
        blocked = blocked + task.taskId,
        blockedTasks = blockedTasks :+ UnplannedTask(manufacturingId, task.id, reason),
      )

  /**
   * Assigns the required minutes of one task starting from `startIdx` to a single employee, splitting over days only.
   *
   * A task is atomic with respect to the workforce: all its slices go to the same employee. The preferred employee is used whenever they can complete
   * the task; otherwise the employee completing it on the earliest day wins, then the one left with the most spare minutes on that day, with the
   * employee id as a deterministic tie-break. Returns the updated state and the day index of the last slice, or [[UnplannedReason.NoFutureCapacity]]
   * when no employee has enough future capacity to complete the task alone.
   */
  private def allocateTask(
      state: PlannerState,
      orderId: OrderId,
      manufacturingId: ScheduledManufacturingId,
      taskId: ScheduledTaskId,
      minutes: Int,
      startIdx: Int,
      workforce: Workforce,
      preferredEmployeeId: Option[EmployeeId],
  ): Either[UnplannedReason, (PlannerState, Int)] =
    val requiredDuration = TaskDuration.applyUnsafe(minutes)

    // Places the whole task on `worker`; gives up once past `bound` (a better allocation is already known) or when they have no capacity left. A
    // saturated day only needs the precomputed capacity horizon to tell whether a later day can still give the employee capacity.
    @tailrec
    def placeOn(
        worker: Worker,
        current: PlannerState,
        idx: Int,
        needed: Int,
        slices: Vector[ScheduledTaskSlice],
        bound: Option[Int],
    ): Option[EmployeeAllocation] =
      if bound.exists(idx > _) then None
      else
        ensureDay(current, idx, workforce.employees) match
          case None => None
          case Some(expanded) =>
            val employee = worker.employee
            val available = expanded.remaining(idx).getOrElse(employee.id, 0)
            if available <= 0 then
              if worker.horizon.exhaustedAfter(expanded.days(idx)) then None
              else placeOn(worker, expanded, idx + 1, needed, slices, bound)
            else
              val assigned = math.min(needed, available)
              val slice = ScheduledTaskSlice(
                orderId,
                manufacturingId,
                taskId,
                expanded.days(idx),
                CandidateEmployee(employee.id, expanded.base(idx)(employee.id), TaskDuration.applyUnsafe(assigned)),
                TaskDuration.applyUnsafe(needed - assigned),
              )
              val updated =
                expanded.copy(remaining = expanded.remaining.updated(idx, expanded.remaining(idx).updated(employee.id, available - assigned)))
              if needed - assigned <= 0 then
                Some(EmployeeAllocation(updated.copy(slices = updated.slices ++ slices :+ slice), idx, available - assigned))
              else placeOn(worker, updated, idx + 1, needed - assigned, slices :+ slice, bound)

    val preferred = preferredEmployeeId.flatMap(id => workforce.workers.find(_.employee.id == id))
    val preferredAllocation = preferred.flatMap(placeOn(_, state, startIdx, minutes, Vector.empty, None))
    val allocation = preferredAllocation.orElse {
      workforce.workers.foldLeft(Option.empty[EmployeeAllocation]) { (best, worker) =>
        placeOn(worker, state, startIdx, minutes, Vector.empty, best.map(_.lastIdx)) match
          case Some(candidate)
              if best.forall(b => candidate.lastIdx < b.lastIdx || (candidate.lastIdx == b.lastIdx && candidate.spareOnLastDay > b.spareOnLastDay)) =>
            Some(candidate)
          case _ => best
      }
    }
    allocation.map(a => (a.state, a.lastIdx)).toRight(UnplannedReason.NoFutureCapacity(requiredDuration))
  end allocateTask

  /** A complete placement of one task on one employee: the resulting state, the day index of its last slice, and the minutes left on that day. */
  private final case class EmployeeAllocation(state: PlannerState, lastIdx: Int, spareOnLastDay: Int)

  @tailrec
  private def ensureDay(state: PlannerState, idx: Int, employees: List[Employee]): Option[PlannerState] =
    if idx < state.days.length then Some(state)
    else
      nextCapacityDay(state.nextSearchFrom, employees, state.now, state.calendar) match
        case None => None
        case Some((day, capacity)) =>
          // `base` keeps the day capacity in whole hours; `remaining` tracks the still-allocatable minutes for that day.
          val remaining = capacity.map { case (employeeId, hours) => employeeId -> hours.value * 60 }
          ensureDay(
            state.copy(
              days = state.days :+ day,
              base = state.base :+ capacity,
              remaining = state.remaining :+ remaining,
              nextSearchFrom = nextDay(day),
            ),
            idx,
            employees,
          )

  @tailrec
  private def nextCapacityDay(
      from: ZonedDateTime,
      employees: List[Employee],
      now: ZonedDateTime,
      calendar: CompanyCalendar,
  ): Option[(ZonedDateTime, Map[EmployeeId, DailyHours])] =
    val candidate = employees.flatMap(nextCapacityDayForEmployee(from, _, calendar)).sortBy(_.epochMilli).headOption
    candidate match
      case None => None
      case Some(day) =>
        val capacity = dailyCapacity(day, employees, now, calendar)
        if capacity.nonEmpty then Some(day -> capacity)
        else nextCapacityDay(nextDay(day), employees, now, calendar)

  private def nextCapacityDayForEmployee(from: ZonedDateTime, employee: Employee, calendar: CompanyCalendar): Option[ZonedDateTime] =
    val firstCandidate = maxDate(startOfDay(from), atStartOfDay(employee.contract.startsOn, from))
    if defaultDailyHours(employee) > 0 then nextDefaultCapacityDay(firstCandidate, employee, calendar)
    else nextPositiveOverrideDay(firstCandidate, employee, calendar)

  @tailrec
  private def nextDefaultCapacityDay(candidate: ZonedDateTime, employee: Employee, calendar: CompanyCalendar): Option[ZonedDateTime] =
    if isBeforeContractStart(candidate, employee) then nextDefaultCapacityDay(nextDay(candidate), employee, calendar)
    else if isAfterContractEnd(candidate, employee) then None
    else
      calendar.closedUntil(candidate.toLocalDate) match
        // A whole closure is skipped at once, as a vacation is below: nobody works until the day after it.
        case Some(lastClosedDay) => nextDefaultCapacityDay(atStartOfDay(lastClosedDay.plusDays(1), candidate), employee, calendar)
        case None if !calendar.isWorkingDay(candidate.toLocalDate) => nextDefaultCapacityDay(nextDay(candidate), employee, calendar)
        case None if employee.hoursOn(candidate.toLocalDate, calendar).value > 0 => Some(candidate)
        case None =>
          vacationEndCovering(candidate, employee) match
            case Some(jumpTo) => nextDefaultCapacityDay(jumpTo, employee, calendar)
            case None => nextDefaultCapacityDay(nextDay(candidate), employee, calendar)

  /** The first future day with a positive working-day override that counts: an override on a weekend or a closure day is ignored. */
  private def nextPositiveOverrideDay(from: ZonedDateTime, employee: Employee, calendar: CompanyCalendar): Option[ZonedDateTime] =
    employee.budgetHours.overrides.collect {
      case WorkingDayOverride(hours, _, day) if hours.value > 0 =>
        atStartOfDay(day, from)
    }.filter { day =>
      !day.isBefore(from) && employee.hoursOn(day.toLocalDate, calendar).value > 0
    }.reduceOption(minDate)

  /** The day after the vacation covering `day` (the first day the employee may be back), when one does. */
  private def vacationEndCovering(day: ZonedDateTime, employee: Employee): Option[ZonedDateTime] =
    employee.budgetHours.overrides.collect {
      case vacation: VacationOverride if vacation.covers(day.toLocalDate) => atStartOfDay(vacation.lastDay.plusDays(1), day)
    }.reduceOption(minDate)

  private def isBeforeContractStart(day: ZonedDateTime, employee: Employee): Boolean =
    day.toLocalDate.isBefore(employee.contract.startsOn)

  /** Whether `day` is past the last day of a fixed-term contract (the end date itself is still a working day). */
  private def isAfterContractEnd(day: ZonedDateTime, employee: Employee): Boolean =
    employee.contract.endsOn.exists(endDate => day.toLocalDate.isAfter(endDate))

  private def defaultDailyHours(employee: Employee): Int = employee.budgetHours.defaultDailyHours.value

  private def orderDelays(openOrders: List[InProgressOrder], slices: Vector[ScheduledTaskSlice]): List[DelayedOrder] =
    val lastDayByOrder = lastPlannedDay(slices)(_.orderId)
    openOrders.flatMap { order =>
      lastDayByOrder
        .get(order.data.id)
        .filter(_.isAfter(order.promisedDeliveryDate))
        .map(DelayedOrder(order.data.id, order.promisedDeliveryDate, _))
    }

  private def manufacturingDelays(openOrders: List[InProgressOrder], slices: Vector[ScheduledTaskSlice]): List[DelayedManufacturing] =
    val lastDayByManufacturing = lastPlannedDay(slices)(_.manufacturingId)
    for
      order <- openOrders
      manufacturing <- order.data.setOfManufacturing.toList
      computedCompletion <- lastDayByManufacturing.get(manufacturing.info.id).toList
      if computedCompletion.isAfter(manufacturing.info.completionDate)
    yield DelayedManufacturing(order.data.id, manufacturing.info.id, manufacturing.info.completionDate, computedCompletion)

  private def lastPlannedDay[K](slices: Vector[ScheduledTaskSlice])(key: ScheduledTaskSlice => K): Map[K, ZonedDateTime] =
    slices.groupBy(key).view.mapValues(_.map(_.day).maxBy(_.epochMilli)).toMap

  private def skippedOrderWarnings(request: PlanningRequest, openOrders: List[InProgressOrder]): List[PlanningWarning] =
    val plannedIds = openOrders.map(_.data.id).toSet
    request.openOrderIds
      .filterNot(plannedIds.contains)
      .map(orderId => PlanningWarning(s"Order $orderId was requested for planning but is not an in-progress order and was skipped"))
end SchedulingService
