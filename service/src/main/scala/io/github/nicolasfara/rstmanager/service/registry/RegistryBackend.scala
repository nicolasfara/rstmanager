package io.github.nicolasfara.rstmanager.service.registry

import java.util.UUID

import io.github.nicolasfara.rstmanager.service.codecs.RegistryCodecs.given

import cats.effect.{ IO, Resource }
import edomata.backend.Backend as EdomataBackend
import edomata.backend.eventsourcing.{ AggregateState, Backend as EventSourcedBackend }
import edomata.core.{ CommandMessage, DomainService }
import edomata.skunk.{ BackendCodec, CirceCodec, SkunkDriver }
import skunk.Session

/**
 * Durable index backend for one entity type.
 *
 * The registry is a singleton stream (address [[RegistryBackend.address]]) inside its own journal namespace, so different entity types keep
 * independent indexes while sharing the same [[EntityRegistry]] model.
 */
object RegistryBackend:
  given BackendCodec[EntityRegistryEvent] = CirceCodec.jsonb
  given BackendCodec[EntityRegistryService.Notification] = CirceCodec.jsonb

  type CommandBackend = EventSourcedBackend[IO, EntityRegistry, EntityRegistryEvent, EntityRegistryError, EntityRegistryService.Notification]

  /** The registry of one entity type: its command backend plus a cached reader of the id set. */
  final case class Backend(commands: CommandBackend, reader: StreamReader[EntityRegistry, EntityRegistryEvent, EntityRegistryError]):
    /** The registry service, compiled once. */
    lazy val service: DomainService[IO, CommandMessage[EntityRegistryService.Command], EntityRegistryError] =
      commands.compile(EntityRegistryService[IO])

  /** Singleton stream id holding the id set for one entity type. */
  val address: String = "registry"

  /** Builds a registry backend on the given journal `namespace` (must be a string literal, required by `SkunkDriver`). */
  inline def build(inline namespace: String, pool: Resource[IO, Session[IO]]): Resource[IO, Backend] =
    for
      commands <- EdomataBackend
        .builder(EntityRegistryService)
        .use(SkunkDriver(namespace, pool))
        .inMemSnapshot(1)
        .withRetryConfig(retryInitialDelay = EntityCommands.retryInitialDelay)
        .build
      reader <- Resource.eval(StreamReader[EntityRegistry, EntityRegistryEvent, EntityRegistryError](namespace, pool, 1))
    yield Backend(commands, reader)

  /** Records that `id` exists; true when this call registered it, false when it was already registered. */
  def register(backend: Backend, id: UUID): IO[Boolean] =
    EntityCommands.dispatch(backend.service, address, EntityRegistryService.Command.Register(id)).map(_.isRight)

  /** Records that `id` no longer exists (idempotent: deregistering an unknown id is ignored). */
  def deregister(backend: Backend, id: UUID): IO[Unit] =
    EntityCommands.dispatch(backend.service, address, EntityRegistryService.Command.Deregister(id)).void

  /**
   * Runs `create`, the creation of the entity `id`, with the id registered first.
   *
   * Registering afterwards could hide the entity for good: a registry write failing after a successful creation leaves it out of every listing, and
   * the client retrying the request creates it a second time. A consumer reacting to the creation (the planning recalculation of an order or
   * employee, through the outbox) also reads the entities through the registry, so the id must be listed before the creation is published. A rejected
   * creation deregisters the id again, but only when this call registered it: an id that was already registered belongs to an existing entity. A
   * creation that fails with an error keeps the id, as it may have been written; the listings drop the ids without an entity, so a dangling id is
   * harmless.
   */
  def createListed[E](backend: Backend, id: UUID)(create: IO[Either[E, Unit]]): IO[Either[E, Unit]] =
    createListed(register(backend, id), deregister(backend, id))(create)

  /** [[createListed]] over the registry operations `register` (true when it registered the id) and `deregister`. */
  private[registry] def createListed[E](register: IO[Boolean], deregister: IO[Unit])(create: IO[Either[E, Unit]]): IO[Either[E, Unit]] =
    register.flatMap { registered =>
      create.flatTap {
        case Left(_) if registered => deregister
        case _ => IO.unit
      }
    }

  /** Reads the current set of registered ids. */
  def ids(backend: Backend): IO[Set[UUID]] =
    backend.reader.get(address).map {
      case AggregateState.Valid(registry, _) => registry.ids
      case _ => Set.empty
    }
end RegistryBackend
