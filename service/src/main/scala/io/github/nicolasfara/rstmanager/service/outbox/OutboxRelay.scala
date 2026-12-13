package io.github.nicolasfara.rstmanager.service.outbox

import scala.concurrent.duration.*

import cats.data.{ NonEmptyChain, NonEmptyList }
import cats.effect.IO
import cats.syntax.all.*
import edomata.backend.{ OutboxItem, OutboxReader }
import fs2.Stream
import org.typelevel.log4cats.slf4j.Slf4jLogger

/**
 * Reacts to the notifications of an edomata outbox a batch at a time: the counterpart of edomata's `OutboxConsumer`, with three differences.
 *
 *   - Every pending item is read before the reaction starts, so the database session of the read is back in the pool while the reaction runs (edomata
 *     keeps it for the whole reaction, and a planning recalculation needs sessions of its own: with a small pool, the consumers would starve the HTTP
 *     requests).
 *   - The reaction gets the whole batch, so it can coalesce what the items ask for (one planning recalculation for many order changes).
 *   - A failing read, reaction or mark is logged and the batch is retried after a growing delay ([[Backoff]]), instead of ending the consumer for
 *     good, and silently. The reactions are idempotent (stable command ids), so retrying a batch is safe.
 *
 * It wakes up at start, catching up with what was left pending, and then on every signal of the backend, raised after each command that published
 * notifications: it never polls.
 */
object OutboxRelay:
  private val logger = Slf4jLogger.getLogger[IO]

  /** The delay before retrying a failed batch: `initial`, doubled on every consecutive failure up to `max`. */
  final case class Backoff(initial: FiniteDuration, max: FiniteDuration)

  /** From one second to one minute: a database restart is caught up within seconds, a long outage is not flooded with retries. */
  val defaultBackoff: Backoff = Backoff(1.second, 1.minute)

  /** Most items a batch holds: a larger backlog (after a long downtime) is handled as several batches, each marked as sent on its own. */
  val maxBatch: Int = 500

  /**
   * The relay of the outbox `reader` (named `name` in the logs), woken up by `wakeUps` (the backend's outbox signal). `react` gets each batch of
   * pending items, in outbox order; the batch is marked as sent once it succeeds.
   */
  def apply[N](name: String, reader: OutboxReader[IO, N], wakeUps: Stream[IO, Unit], backoff: Backoff)(
      react: NonEmptyList[OutboxItem[N]] => IO[Unit],
  ): Stream[IO, Nothing] =
    (Stream.emit(()) ++ wakeUps).evalMap(_ => retrying(name, backoff, backoff.initial)(drain(reader)(react))).drain

  /** Reads every pending item of `reader`, then reacts to them and marks them as sent, a batch of at most [[maxBatch]] at a time. */
  def drain[N](reader: OutboxReader[IO, N])(react: NonEmptyList[OutboxItem[N]] => IO[Unit]): IO[Unit] =
    reader.read.compile.toList.flatMap { pending =>
      pending.grouped(maxBatch).toList.traverse_ { batch =>
        NonEmptyList.fromList(batch).traverse_(items => react(items) >> reader.markAllAsSent(NonEmptyChain.fromNonEmptyList(items)))
      }
    }

  private def retrying(name: String, backoff: Backoff, delay: FiniteDuration)(run: IO[Unit]): IO[Unit] =
    run.handleErrorWith { error =>
      logger.error(error)(s"The $name outbox relay failed; retrying in $delay.") >>
        IO.sleep(delay) >> retrying(name, backoff, (delay * 2).min(backoff.max))(run)
    }
end OutboxRelay
