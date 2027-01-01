package io.github.nicolasfara.rstmanager

import java.util.UUID

/**
 * Deterministic UUIDs for test fixtures, in place of `UUID.randomUUID()`: every run of a suite builds the same ids, so a failure reproduces exactly.
 *
 * Each suite owns its sequence (`private val ids = TestIds()`, declared before the fixtures that use it): `next()` yields distinct ids in a fixed
 * order. Their most significant bits are [[TestIds.namespace]], so they never collide with the hand-written `00000000-0000-0000-0000-…` literals
 * of the fixtures.
 */
final class TestIds:
  private var issued = 0L

  /** The next id of the sequence. */
  def next(): UUID =
    issued += 1
    UUID(TestIds.namespace, issued)
end TestIds

object TestIds:
  /** The most significant bits of every generated id (`00007e57-…`). */
  val namespace: Long = 0x7e57L << 32
