package io.github.nicolasfara.rstmanager.service.registry

import cats.effect.{ IO, Resource }
import cats.syntax.all.*
import edomata.backend.{ EventMessage, EventMetadata }
import edomata.backend.eventsourcing.{ AggregateState, SnapshotStore }
import edomata.core.ModelTC
import edomata.skunk.BackendCodec
import skunk.*
import skunk.codec.all.*
import skunk.data.Arr
import skunk.implicits.*

/**
 * Batched, cached read side of one edomata journal namespace.
 *
 * edomata's `repository.get` reads one stream per round trip and never caches what it folds, so listing N entities costs N queries, each replaying
 * its whole stream. [[getAll]] loads any number of streams in one query and keeps the folded states in an LRU cache of its own, so a later read only
 * fetches the events appended since. Every read still asks the journal for newer events, so a cached state is a starting point, never an answer.
 *
 * The events are folded as they stream in, so a cold read of a long stream (the planning stream keeps every past plan) holds the folded states only,
 * never the whole history.
 *
 * The cache is not shared with the command handler on purpose: edomata trusts the states in its own cache without checking the journal, so a state
 * folded here and racing a command could make every retry of that command decide on a stale version.
 */
final class StreamReader[S, E, R] private (
    pool: Resource[IO, Session[IO]],
    newEvents: Query[(Arr[String], Arr[Long]), EventMessage[E]],
    cache: SnapshotStore[IO, S],
)(using model: ModelTC[S, E, R]):

  /** The current state of stream `id` (the initial state when the stream has no events). */
  def get(id: String): IO[AggregateState[S, E, R]] =
    getAll(List(id)).map(_.getOrElse(id, StreamReader.initial[S, E, R]))

  /** The current state of every stream in `ids`, read in a single query. */
  def getAll(ids: List[String]): IO[Map[String, AggregateState[S, E, R]]] =
    val streams = ids.distinct
    if streams.isEmpty then IO.pure(Map.empty)
    else
      for
        cached <- streams.traverse(id => cache.get(id).map(id -> _.getOrElse(StreamReader.initial[S, E, R])))
        // A state of version n folded the events 0..n-1, so the events still to fold are those of version n onwards.
        args = (Arr(streams*), Arr(cached.map(_._2.version)*))
        start: Map[String, AggregateState[S, E, R]] = cached.toMap
        folded <- pool.use(_.stream(newEvents)(args, StreamReader.fetchSize).compile.fold(start)(StreamReader.foldInto))
        _ <- folded.toList.traverse_ {
          case (id, AggregateState.Valid(state, version)) => cache.put(id, AggregateState.Valid(state, version))
          case _ => IO.unit
        }
      yield folded
    end if
  end getAll

  /** The valid state of each of `ids` (addressed by `stream`), read in a single query: conflicted streams are left out. */
  def valid[K](ids: List[K])(stream: K => String): IO[Map[K, S]] =
    getAll(ids.map(stream)).map { states =>
      ids.flatMap(id => states.get(stream(id)).collect { case AggregateState.Valid(state, _) => id -> state }).toMap
    }
end StreamReader

object StreamReader:
  /** Cache size for the per-entity namespaces: far above today's entity counts, and a folded aggregate weighs a few kilobytes at most. */
  val entityCacheSize: Int = 10_000

  /** Rows fetched per round trip while the events stream in. */
  private val fetchSize: Int = 512

  /** A reader of the journal in schema `namespace` (the namespace given to `SkunkDriver`), caching up to `cacheSize` folded streams. */
  def apply[S, E, R](namespace: String, pool: Resource[IO, Session[IO]], cacheSize: Int)(using
      model: ModelTC[S, E, R],
      codec: BackendCodec[E],
  ): IO[StreamReader[S, E, R]] =
    SnapshotStore.inMem[IO, S](cacheSize).map(new StreamReader(pool, newEvents(namespace, codec), _))

  /** The state of a stream without events: the initial state, at version 0. */
  def initial[S, E, R](using model: ModelTC[S, E, R]): AggregateState.Valid[S] = AggregateState.Valid(model.initial, 0L)

  /** Folds `event` onto `state` like edomata does: the first rejected event turns the state into a conflict, which later events leave as it is. */
  def step[S, E, R](state: AggregateState[S, E, R], event: EventMessage[E])(using model: ModelTC[S, E, R]): AggregateState[S, E, R] =
    state match
      case AggregateState.Valid(current, version) =>
        model.transition(event.payload)(current).fold(AggregateState.Conflicted(current, event, _), AggregateState.Valid(_, version + 1))
      case conflicted => conflicted

  /** Folds `events` (in version order) onto `last`; see [[step]]. */
  def fold[S, E, R](last: AggregateState[S, E, R], events: List[EventMessage[E]])(using model: ModelTC[S, E, R]): AggregateState[S, E, R] =
    events.foldLeft(last)(step)

  /** Folds `event` onto the state of its stream among `states`; an event of a stream that was not asked for is ignored. */
  def foldInto[S, E, R](states: Map[String, AggregateState[S, E, R]], event: EventMessage[E])(using
      model: ModelTC[S, E, R],
  ): Map[String, AggregateState[S, E, R]] =
    states.updatedWith(event.metadata.stream)(_.map(step(_, event)))

  /** The events of each stream from a given version onwards; the `(stream, version)` index of the journal serves the join. */
  private def newEvents[E](namespace: String, codec: BackendCodec[E]): Query[(Arr[String], Arr[Long]), EventMessage[E]] =
    val metadata = (uuid *: timestamptz *: int8 *: int8 *: text).to[EventMetadata]
    // Wrapped in a 1-tuple, like edomata does, so the twiddle of an abstract `E` can be mapped to the event message.
    val payload = codec.codec.imap(_ *: EmptyTuple)(_.head)
    sql"""
      select j.id, j.time, j.seqnr, j.version, j.stream, j.payload
      from unnest(${_text}, ${_int8}) as k(stream, version)
      join "#$namespace".journal j on j.stream = k.stream and j.version >= k.version
      order by j.stream, j.version
    """.query((metadata *: payload).to[EventMessage[E]])
end StreamReader
