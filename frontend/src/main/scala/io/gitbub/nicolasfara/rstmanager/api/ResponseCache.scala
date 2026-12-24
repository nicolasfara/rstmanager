package io.gitbub.nicolasfara.rstmanager.api

import scala.collection.mutable
import scala.concurrent.{ ExecutionContext, Future }
import scala.util.Success

/**
 * The short-lived cache of the GET responses of [[ApiClient]], DOM-free so it can be unit-tested (`now` is the clock in milliseconds).
 *
 * Identical requests in flight share one response, and a response `cacheable` stays served for `ttlMs` milliseconds. Every mutation calls
 * [[invalidate]] when it starts and again when it completes: the cached responses are dropped, and a request started before (its generation is older)
 * is neither joined by a later request nor cached when it answers, since it may hold the data from before the mutation.
 */
final class ResponseCache[V](ttlMs: Double, now: () => Double, cacheable: V => Boolean):

  private final case class Entry(value: V, expiresAt: Double)

  /** A request in flight, with the generation it started in. */
  private final case class Pending(generation: Long, response: Future[V])

  private val entries = mutable.Map.empty[String, Entry]
  private val inFlight = mutable.Map.empty[String, Pending]

  /** Bumped by every [[invalidate]]: a request of an older generation may answer with data from before the last mutation. */
  private var generation = 0L

  /**
   * The response of `key`: the cached one while it is fresh, else the one in flight of the current generation, else `fetch()`, which is shared with
   * the identical requests made while it runs and cached when it answers with a `cacheable` value, unless a mutation started or completed meanwhile.
   */
  def get(key: String)(fetch: () => Future[V])(using ExecutionContext): Future[V] =
    entries.get(key).filter(entry => now() < entry.expiresAt) match
      case Some(entry) => Future.successful(entry.value)
      case None =>
        inFlight.get(key).filter(_.generation == generation) match
          case Some(pending) => pending.response
          case None =>
            val started = generation
            val response = fetch()
            val pending = Pending(started, response)
            inFlight(key) = pending
            response.onComplete { outcome =>
              // A newer request for the same key may have replaced this one meanwhile: only this one's entry is removed.
              if inFlight.get(key).exists(_ eq pending) then inFlight.remove(key)
              outcome match
                case Success(value) if started == generation && cacheable(value) => store(key, value)
                case _ => ()
            }
            response

  /** A mutation starts or completes: every cached response is dropped, and the requests in flight can no longer be joined or cached. */
  def invalidate(): Unit =
    generation += 1
    entries.clear()

  /** Forgets everything, the requests in flight included (login/logout, so no data leaks across sessions). */
  def clear(): Unit =
    invalidate()
    inFlight.clear()

  /** The keys with a cached response, expired or not (for tests). */
  private[api] def cachedKeys: Set[String] = entries.keySet.toSet

  /** Caches `value` under `key`, dropping the expired entries first so the cache never grows with responses nobody reads again. */
  private def store(key: String, value: V): Unit =
    val at = now()
    entries.filterInPlace((_, entry) => at < entry.expiresAt)
    entries(key) = Entry(value, at + ttlMs)
end ResponseCache
