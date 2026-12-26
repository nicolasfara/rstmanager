package io.github.nicolasfara.rstmanager.service.outbox

import java.time.OffsetDateTime

import scala.concurrent.duration.*

import cats.data.{ NonEmptyChain, NonEmptyList }
import cats.effect.{ IO, Ref }
import cats.effect.unsafe.implicits.global
import edomata.backend.{ OutboxItem, OutboxReader }
import edomata.core.MessageMetadata
import fs2.Stream
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class OutboxRelayTest extends AnyFlatSpecLike:
  private val time: OffsetDateTime = OffsetDateTime.parse("2026-06-15T10:15:30Z").nn
  private val fast: OutboxRelay.Backoff = OutboxRelay.Backoff(1.milli, 2.millis)

  private def item(seqNr: Long): OutboxItem[String] = OutboxItem(seqNr, "stream", time, s"n$seqNr", MessageMetadata("command"))

  /**
   * An outbox whose pending items are those not marked as sent yet; its first `failingReads` reads fail. It records whether a read stream has been
   * consumed to its end (its database session released) and the items marked as sent.
   */
  private final class FakeOutbox(
      pending: Ref[IO, List[OutboxItem[String]]],
      sent: Ref[IO, List[Long]],
      failingReads: Ref[IO, Int],
      readDone: Ref[IO, Boolean],
  ) extends OutboxReader[IO, String]:
    override def read: Stream[IO, OutboxItem[String]] =
      Stream.eval(failingReads.getAndUpdate(_ - 1)).flatMap { failures =>
        if failures > 0 then Stream.raiseError[IO](new RuntimeException("database down"))
        else Stream.exec(readDone.set(false)) ++ Stream.evalSeq(pending.get) ++ Stream.exec(readDone.set(true))
      }
    override def markAllAsSent(items: NonEmptyChain[OutboxItem[String]]): IO[Unit] =
      val seqNrs = items.toChain.toList.map(_.seqNr)
      sent.update(_ ++ seqNrs) >> pending.update(_.filterNot(item => seqNrs.contains(item.seqNr)))

    def add(items: List[OutboxItem[String]]): IO[Unit] = pending.update(_ ++ items)

  private final case class Fixture(outbox: FakeOutbox, sent: Ref[IO, List[Long]], readDone: Ref[IO, Boolean])

  private def fixture(items: List[OutboxItem[String]], failingReads: Int): Fixture =
    (for
      pending <- Ref.of[IO, List[OutboxItem[String]]](items)
      sent <- Ref.of[IO, List[Long]](Nil)
      failures <- Ref.of[IO, Int](failingReads)
      readDone <- Ref.of[IO, Boolean](false)
    yield Fixture(FakeOutbox(pending, sent, failures, readDone), sent, readDone)).unsafeRunSync()

  /** A reaction recording the seqNrs of each batch it gets, failing on its first `failures` batches. */
  private def recording(batches: Ref[IO, List[List[Long]]], failures: Ref[IO, Int]): NonEmptyList[OutboxItem[String]] => IO[Unit] =
    batch =>
      batches.update(_ :+ batch.toList.map(_.seqNr)) >>
        failures.getAndUpdate(_ - 1).flatMap(left => IO.raiseWhen(left > 0)(new RuntimeException("reaction down")))

  private def relay(fixture: Fixture, wakeUps: Stream[IO, Unit], failingReactions: Int): List[List[Long]] =
    (for
      batches <- Ref.of[IO, List[List[Long]]](Nil)
      failures <- Ref.of[IO, Int](failingReactions)
      _ <- OutboxRelay("test", fixture.outbox, wakeUps, fast)(recording(batches, failures)).compile.drain
      seen <- batches.get
    yield seen).unsafeRunSync()

  "OutboxRelay" should "react to what is pending at start in one batch, then mark it as sent" in:
    val setup = fixture(List(item(1L), item(2L), item(3L)), failingReads = 0)

    relay(setup, Stream.empty, failingReactions = 0) shouldEqual List(List(1L, 2L, 3L))
    setup.sent.get.unsafeRunSync() shouldEqual List(1L, 2L, 3L)

  it should "retry a batch whose reaction fails, marking it as sent only once it succeeds" in:
    val setup = fixture(List(item(1L), item(2L)), failingReads = 0)

    relay(setup, Stream.empty, failingReactions = 1) shouldEqual List(List(1L, 2L), List(1L, 2L))
    setup.sent.get.unsafeRunSync() shouldEqual List(1L, 2L)

  it should "retry a failing read instead of stopping" in:
    val setup = fixture(List(item(5L)), failingReads = 2)

    relay(setup, Stream.empty, failingReactions = 0) shouldEqual List(List(5L))
    setup.sent.get.unsafeRunSync() shouldEqual List(5L)

  it should "read every pending item before reacting, so the read session is released during the reaction" in:
    val setup = fixture(List(item(1L), item(2L)), failingReads = 0)
    val readDoneDuringReaction = (for
      seen <- Ref.of[IO, List[Boolean]](Nil)
      _ <- OutboxRelay("test", setup.outbox, Stream.empty, fast)(_ => setup.readDone.get.flatMap(done => seen.update(_ :+ done))).compile.drain
      result <- seen.get
    yield result).unsafeRunSync()

    readDoneDuringReaction shouldEqual List(true)

  it should "split a large backlog into batches of at most maxBatch items, each marked as sent" in:
    val backlog = OutboxRelay.maxBatch * 2 + 1
    val setup = fixture((1 to backlog).toList.map(n => item(n.toLong)), failingReads = 0)

    relay(setup, Stream.empty, failingReactions = 0).map(_.size) shouldEqual List(OutboxRelay.maxBatch, OutboxRelay.maxBatch, 1)
    setup.sent.get.unsafeRunSync() shouldEqual (1 to backlog).toList.map(_.toLong)

  it should "wake up on every signal, reacting only to what is still pending" in:
    val setup = fixture(List(item(1L)), failingReads = 0)
    // A command publishes two notifications and signals; then a signal arrives with nothing new.
    val wakeUps = Stream.exec(setup.outbox.add(List(item(2L), item(3L)))) ++ Stream.emit(()) ++ Stream.emit(())

    relay(setup, wakeUps, failingReactions = 0) shouldEqual List(List(1L), List(2L, 3L))
    setup.sent.get.unsafeRunSync() shouldEqual List(1L, 2L, 3L)
end OutboxRelayTest
