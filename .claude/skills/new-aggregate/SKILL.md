---
name: new-aggregate
description: Scaffold a new event-sourced aggregate or CRUD resource in rstmanager as a complete vertical slice (domain → service wiring → HTTP API → codecs + golden fixtures → journal check → frontend mirror/page → tests), modelled on the Supplier slice. Use when asked to add a new entity, aggregate, master-data record, or resource to any bounded context.
---

# Nuovo aggregato: vertical slice completa

Modello da copiare: la slice **Supplier**. Leggila per intero prima di
scrivere: è piccola e contiene ogni convenzione.

```
domain/.../warehouse/domain/supplier/{SupplierId,Supplier,SupplierError,SupplierAggregate,SupplierService}.scala
domain/.../warehouse/domain/supplier/events/SupplierEvent.scala
service/.../warehouse/service/{SupplierApp,SupplierHttpApi}.scala
service/.../service/codecs/{WarehouseCodecs,SupplierEventSchema}.scala
```

## 0. Modello (prima di scrivere codice)

Scrivi all'utente, in poche righe: gli stati del ciclo di vita, i comandi, gli
eventi, gli errori, le invarianti, le notification (chi deve reagire?) e i
riferimenti ad altri aggregati (come vengono verificati?). Se una scelta di
prodotto è ambigua, chiedi prima di procedere.

## 1. Domain (`domain/.../<context>/domain/<agg>/`)

1. `XId`: opaque type su UUID, come `SupplierId`.
2. `X`: `final case class ... derives CanEqual`, campi raffinati con iron
   (`DescribedAs[..., "messaggio italiano"]`), smart constructor `createX` con
   `ValidatedNec[String, X]` e normalizzazione via `TextInput`.
3. `XError`: enum, con almeno `XAlreadyExists`, `XNotFound`, `XIdMismatch`.
4. `events/XEvent`: enum al passato. È uno schema persistito da questo momento.
5. `XAggregate`: `Empty | Active | Deleted`, decisioni `this.decide {…}.validate(_.mustBeX)`,
   companion `DomainModel` con un fold totale.
6. `XService`: `Command`, `Notification`, `App.router`, `mustTargetOwnStream`.
7. Test `XTest` (smart constructor) e `XServiceTest` (ogni comando accettato o
   rifiutato, con l'errore esatto e le notification pubblicate).

`sbt domain/test`

## 2. Codec e schema del journal (`service/.../service/codecs/`)

1. In `<Context>Codecs`: codec dei value object, `val xEventData: Codec.AsObject[XEvent] = deriveCodec`,
   `given Codec[XEvent] = EventSchema.codec(XEventSchema)` e il codec della `Notification`.
2. `XEventSchema extends DerivedEventSchema[XEvent](using <Context>Codecs.xEventData)`
   con `currentVersion = 1`, `noUpcasters`, `legacyVersion = 1`.
3. Fixture golden `service/src/test/resources/golden/x-events/v1-<case>.json`,
   **una per caso** (più una "minimal" se ci sono campi opzionali), nel formato
   `{"version": 1, "event": {"<Case>": {...}}}`. Le date nel formato `…ss.SSSXXX`.
4. `XEventSchemaTest extends JournalGoldenSuite[XEvent]("x-events", XEventSchema, JournalGoldenSuite.caseNames[XEvent])`
   con `legacy = Nil`.

## 3. App e HTTP (`service/.../<context>/service/`)

1. `XApp`: `Store`, `build(pool)` con `SkunkDriver("<plural>", pool)`,
   `RegistryBackend.build("<x>_index", pool)` se serve elencare, `StreamReader`,
   operazioni via `EntityCommands.dispatch`, create via `RegistryBackend.createListed`.
2. `XHttpApi`: DTO `XRequest` (`toDomain`, `example`) e `XResponse` (`fromDomain`),
   `failure` esaustivo con codici kebab-case e messaggi italiani, endpoint da
   `Secured.base`, `routes` con `security.secure(ep, Role.X, internal)`.
   Il `GET /<plural>` risponde con una pagina: `ListParams.input` + `XList.page`
   (ricerca, colonne e ordine di default in `shared`, `api.list`, con la sua spec).
3. Wiring:
   - `planning/service/PlanningHttpServer.scala`: `x <- XApp.build(pool)` e passaggio all'`ApiServer`;
   - `service/ApiServer.scala`: parametro `Store` + `XHttpApi.routes(...)`;
   - `service/journalcheck/JournalCheck.scala`: journal `RowCheck.journal(XAggregate, Decoder[XEvent])`,
     outbox `RowCheck.outbox(Decoder[XService.Notification])` e `registry("<x>_index")`.
     **Da non dimenticare**: senza, il controllo pre-deploy ignora il nuovo journal.
4. Test: DTO (`toDomain`/`fromDomain`, `failure`) e l'`example` dentro
   `OpenApiExamplesTest` (deve validare).
5. Se altri contesti devono reagire: consumer sulla notification via `OutboxRelay`,
   idempotente (`EntityCommands.dispatchAs` con id stabile).

`sbt service/test`

## 4. Frontend (se la risorsa ha una UI)

Delega all'agente `scala-laminar-frontend` o segui la skill `new-frontend-form`:
DTO in `shared/…/api/XDtos.scala` → metodi in `ApiClient` → tick in `AppBus` →
`XForm` (puro) + `XFormSpec` → `XFormView` → `XTab`/`XPage` con ricerca e
paginazione → voce di navigazione e role gating.

## 5. Chiusura

- `scripts/check.sh`, poi `scripts/check.sh --ci` prima della PR.
- Aggiorna `docs/_docs/tactical-design.md` / `bounded-contexts.md` se nasce un
  nuovo aggregate root o un nuovo contesto.
- Commit `feat(<context>): <effetto per l'utente>`.
