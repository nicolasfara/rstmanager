package io.github.nicolasfara.rstmanager.service.registry

import scala.concurrent.duration.*

import cats.effect.IO
import cats.syntax.all.*
import edomata.core.{ CommandMessage, DomainService }

/**
 * How the application backends send commands to their edomata services: under a command id (fresh, or a deterministic one the caller derives so that
 * a resent command is handled once), stamped with the current time, the first rejection standing for the whole decision.
 */
object EntityCommands:
  /**
   * Delay before the first retry of a command that lost a version race on its stream; edomata doubles it on every retry, five attempts at most. It is
   * edomata's own default, pinned here so that every backend states it.
   */
  val retryInitialDelay: FiniteDuration = 2.seconds

  /** Sends `command` to the stream `address` of `service` under a fresh command id. */
  def dispatch[C, R](service: DomainService[IO, CommandMessage[C], R], address: String, command: C): IO[Either[R, Unit]] =
    IO.randomUUID.flatMap(commandId => dispatchAs(service, address, command, commandId.toString))

  /** Sends `command` to the stream `address` of `service` under `commandId`. */
  def dispatchAs[C, R](service: DomainService[IO, CommandMessage[C], R], address: String, command: C, commandId: String): IO[Either[R, Unit]] =
    IO.realTimeInstant.flatMap(now => service(CommandMessage(commandId, now, address, command))).map(_.bimap(_.head, _ => ()))
end EntityCommands
