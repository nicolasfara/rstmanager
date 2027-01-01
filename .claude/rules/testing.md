---
paths:
  - "**/src/test/**"
---

# Test

ScalaTest (`AnyFlatSpecLike` + `Matchers.*`) e ScalaCheck per le proprietà.
Nomi: `XTest` su JVM (domain, service), `XSpec` nel frontend (Scala.js).
Il package rispecchia quello del codice testato.

## Cosa testare e dove

| Cosa | Dove | Come |
|---|---|---|
| Smart constructor, value object | domain | input grezzi → normalizzazione; accumulo di **tutti** gli errori |
| Decisioni e fold di un aggregato | domain `XServiceTest` | `XService[Id].execute(RequestContext(message, state))` → `EdomatonResult` |
| Leggi algebriche (monoidi, idempotenza, commutatività) | domain | proprietà ScalaCheck |
| Scheduler / planner | domain | esempi + oracolo differenziale (`SchedulingServiceOracle`) |
| Codec JSON e schema del journal | service `codecs/` | round-trip; `JournalGoldenSuite` per ogni famiglia di eventi |
| DTO HTTP, esempi OpenAPI | service | `toDomain`/`fromDomain`, mapping `failure` |
| Reazioni cross-context | service | idempotenza (stesso batch due volte = un effetto) |
| Persistenza su Postgres vero (SQL di `StreamReader`, registry, outbox, replay, `JournalCheck`) | service `PostgresIntegrationTest` | Testcontainers con l'immagine del compose, un database per test; senza Docker è annullata, in CI (`CI`) fallisce |
| Logica UI estratta | frontend `XSpec` | oggetti puri (`XForm`, `XDrafts`, …), niente DOM |

## Convenzioni

- Fixture **deterministiche**: UUID letterali
  (`UUID.fromString("00000000-0000-0000-0000-0000000005a1").nn`) e istanti
  fissi (`Instant.parse("2026-06-14T12:00:00Z").nn`). Mai `now`/`randomUUID`.
- Helper privati nel test (`run`, `rejection`, costruttori di fixture) invece di
  ripetere il setup. Fixture condivise di un contesto: `XFixtures.scala`.
- Un test di rifiuto controlla l'**errore esatto** (`List(XNotFound)`), non solo
  il fatto che ci sia stato un rifiuto.
- `fail(...)` con un messaggio utile nei rami inattesi dei `match`.
- Il nome del test descrive il comportamento in inglese:
  `"SupplierService" should "reject creating an existing supplier, active or deleted"`.
- Fixture golden: solo nuovi file (vedi `event-schema.md`).
- Esecuzione mirata: `sbt "domain/testOnly *SupplierServiceTest"`.
- Ogni bug fix parte da un test che fallisce.
