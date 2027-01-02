---
paths:
  - "service/**/*.scala"
---

# Modulo `service`: shell effettuale

**Slice di riferimento**: `warehouse/service/SupplierApp.scala` e
`SupplierHttpApi.scala`. Il wiring complessivo: `planning/service/PlanningApp.scala` (l'`IOApp` `Main`:
risorse, backend, consumer, scheduler) → `PlanningHttpServer` → `service/ApiServer.scala` (route).

## `XApp`: backend e letture

```scala
object XApp:
  given BackendCodec[XEvent] = CirceCodec.jsonb
  given BackendCodec[XService.Notification] = CirceCodec.jsonb
  type EntityBackend = EventSourcedBackend[IO, XAggregate, XEvent, XError, XService.Notification]
  final case class Store(entity: EntityBackend, registry: RegistryBackend.Backend, reader: StreamReader[...]):
    lazy val service = entity.compile(XService[IO])       // compilato una volta
  def build(pool: Resource[IO, Session[IO]]): Resource[IO, Store] = ...
    Backend.builder(XService).use(SkunkDriver("<plural>", pool)).inMemSnapshot(200)
      .withRetryConfig(retryInitialDelay = EntityCommands.retryInitialDelay).build
```

- I comandi passano **sempre** da `EntityCommands.dispatch` (id fresco) o
  `dispatchAs` (id deterministico, per reazioni idempotenti), che timbrano
  l'ora con `IO.realTimeInstant`. Non costruire `CommandMessage` a mano.
  Eccezione documentata: `PlanningApp` lo costruisce per il ricalcolo del piano,
  con command id deterministico (uno al giorno per il consolidamento) e l'ora
  da `PlanningClock` troncata al millisecondo. Un nuovo caso simile va motivato
  allo stesso modo.
- Le create elencabili usano `RegistryBackend.createListed` (prima si registra
  l'id, poi si crea): così la lista non perde entità.
- Le letture in blocco usano `StreamReader.valid(ids)` (una query), non N letture.
- Le funzioni pubbliche dell'`XApp` hanno la forma `(store, ...) => IO[Either[XError, Unit]]`
  per i comandi e `IO[Option[X]]` / `IO[List[X]]` per le letture.

## `XHttpApi`: contratto HTTP

Un `object` per risorsa, in quest'ordine:

1. **DTO** `XRequest` (con `toDomain(id): ValidatedNec[String, X]` e un
   `example` realistico in italiano) e `XResponse` (con `fromDomain`). I DTO
   sono separati dai tipi di dominio, così il dominio può cambiare senza
   rompere il client.
2. `failure(error: XError, id): ApiFailure`: `match` **esaustivo** →
   `notFound` / `conflict("<kebab-code>", "<messaggio italiano>", details)`.
3. `given Codec` (`deriveCodec`) e `given Schema` (`Schema.derived`).
4. Endpoint tapir da `Secured.base`: `.tag(...)`, `.summary("...")` in inglese,
   `.in(jsonBody[...].example(...))`, `.out(...)`. `def endpoints` li elenca
   per l'OpenAPI.
5. `routes(...)`: `security.secure(endpoint, Role.X, internal)(logic)`. Ruoli:
   `Viewer` per le letture, `Admin` (o `Operator` per il lavoro operativo di
   reparto) per le scritture. L'autorizzazione vive **solo** qui.
6. Le funzioni `xLogic` sono `private` e restituiscono `IO[Either[ApiFailure, A]]`:
   prima validano (`toDomain(...).toEither`, `Left` → `validation(errors)`),
   poi chiamano l'`XApp`, infine mappano con `bimap(failure(_, id), ...)`.

- Path REST: `/api/v1/<context>/<plural>` e `/{id}`; `POST` crea (id generato
  dal server con `IO.randomUUID`), `PUT` sostituisce, `DELETE` → `204`.
- Collezioni (modello: `GET /orders`): `GET /<plural>` risponde **sempre** con una
  pagina (`Page`: `items`, `total`, `offset`, `limit`), mai con un array.
  `ListParams.input(colonne)` per i parametri, `toQuery` per validarli (422 con
  tutti gli errori), `XList.page` di `shared` per cercare, ordinare e tagliare. I
  filtri sono query parameter della collezione (`?status=…`, ripetibile): niente
  path come `/page` o `/active`. Unica eccezione: `/company-calendar/closures`, un
  insieme piccolo che la UI mostra sempre per intero, risponde con un array.
- Le regole cross-aggregato (es. "fornitore usato da materiali") si verificano
  nella logica dell'endpoint, prima del comando, con un `conflict` esplicito.
- I DTO dell'API stanno nel modulo `shared` (`shared/src/.../api/XDtos.scala`),
  con i codec: l'`XHttpApi` li riesporta (`export api.XDtos.{ XRequest, … }`) e
  aggiunge solo ciò che è del service come extension in un `given` (vedi
  `.claude/rules/shared.md`). Lo schema tapir (`Schema.derived`) resta qui.
  Dopo una modifica del contratto aggiorna il metodo in `ApiClient`.

## Codec

- `codecs/<Context>Codecs`: codec circe di dominio (eventi, value object),
  con decodifica tollerante per i campi aggiunti nel tempo (`Option` /
  default in decodifica). Le date passano solo da `CommonCodecs`.
- Journal: ogni famiglia di eventi ha un `XEventSchema` (versionato) e una
  suite golden. Regole in `event-schema.md`.

## Reazioni cross-context

- Notification edomata → outbox → `OutboxRelay` (batch, retry con backoff,
  nessun polling) → reazione (`PlanningDependencyConsumer`,
  `Warehouse*Reconciler`). Le reazioni sono **idempotenti**: command id stabile
  derivato dall'item (`dispatchAs`).
- Ricalcolo del planning: event-driven + `PlanningDailyScheduler` (05:00
  Europe/Rome, un command id al giorno) + `PlanningFreshnessGuard`. **Mai**
  polling periodico.
- Il tempo aziendale si legge solo da `PlanningClock`.

## Persistenza

- Un nome di tabella/journal per aggregato (`SkunkDriver("suppliers", …)`),
  registry `"<x>_index"`. Cambiarlo orfana i dati: non farlo.
- `JournalCheck` verifica che una release sappia leggere tutti i journal di un DB:
  se tocchi uno schema, fallo girare (README, § "Pre-deploy journal check").
