package io.github.nicolasfara.rstmanager.service.registry

import java.time.OffsetDateTime
import java.util.UUID

import cats.data.{ NonEmptyChain, ValidatedNec }
import cats.syntax.all.*
import edomata.backend.{ EventMessage, EventMetadata }
import edomata.backend.eventsourcing.AggregateState
import edomata.core.DomainModel
import org.scalatest.flatspec.AnyFlatSpecLike
import org.scalatest.matchers.should.Matchers.*

class StreamReaderTest extends AnyFlatSpecLike:
  /** A counter that rejects negative increments. */
  private object Counter extends DomainModel[Int, Int, String]:
    override def initial: Int = 0
    override def transition: Int => Int => ValidatedNec[String, Int] =
      increment => total => if increment < 0 then s"negative increment $increment".invalidNec else (total + increment).validNec

  import Counter.given

  private val time: OffsetDateTime = OffsetDateTime.parse("2026-06-15T10:15:30Z").nn

  private def event(stream: String, version: Long, increment: Int): EventMessage[Int] =
    EventMessage(EventMetadata(UUID.nameUUIDFromBytes(s"$stream-$version".getBytes).nn, time, version, version, stream), increment)

  "StreamReader.fold" should "fold the events of a stream from its initial state, one version each" in:
    StreamReader.fold(StreamReader.initial[Int, Int, String], List(event("a", 0L, 2), event("a", 1L, 3))) shouldEqual AggregateState.Valid(5, 2L)

  it should "continue from a cached state, folding only the newer events" in:
    StreamReader.fold[Int, Int, String](AggregateState.Valid(5, 2L), List(event("a", 2L, 4))) shouldEqual AggregateState.Valid(9, 3L)

  it should "stop at the first rejected event, leaving the conflict as it is" in:
    val rejected = event("a", 1L, -1)

    StreamReader.fold(StreamReader.initial[Int, Int, String], List(event("a", 0L, 2), rejected, event("a", 2L, 3))) shouldEqual
      AggregateState.Conflicted(2, rejected, NonEmptyChain.one("negative increment -1"))

  "StreamReader.foldInto" should "fold each event onto its own stream, ignoring the streams that were not asked for" in:
    val start: Map[String, AggregateState[Int, Int, String]] =
      Map("a" -> StreamReader.initial[Int, Int, String], "b" -> AggregateState.Valid(10, 1L))
    val events = List(event("a", 0L, 1), event("a", 1L, 1), event("b", 1L, 5), event("c", 0L, 7))

    events.foldLeft(start)(StreamReader.foldInto) shouldEqual Map(
      "a" -> AggregateState.Valid(2, 2L),
      "b" -> AggregateState.Valid(15, 2L),
    )
end StreamReaderTest
