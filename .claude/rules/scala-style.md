---
paths:
  - "**/*.scala"
---

# Stile e organizzazione del codice Scala

Vale per tutti i moduli. Prima regola: **copia l'analogo più vicino** (un altro
aggregato, un'altra `HttpApi`, un altro form). La coerenza conta più dell'eleganza.

## Sintassi e formattazione

- Scala 3 con indentazione significativa (`:` / `then` / `do`), niente graffe
  salvo lambda `{ case ... }` e blocchi `this.decide { ... }` / `App.router { ... }`.
- `end X` sui blocchi di ≥ 20 righe (scalafmt lo inserisce/rimuove da solo).
- maxColumn 150, indent 2, **trailing comma sempre** nelle liste multilinea.
- Non formattare a mano: `sbt scalafmtAll`. Scrivi codice già vicino a quella forma.

## Import (OrganizeImports)

Gruppi separati da una riga vuota, in quest'ordine:

1. `java.` / `javax.`
2. `scala.`
3. librerie di terze parti (cats, circe, edomata, iron, sttp, laminar, …)
4. `io.github.nicolasfara` (frontend: `io.gitbub.nicolasfara`)

Nello stesso gruppo i simboli vengono prima dei package. Usa selettori uniti
(`{ A, B }`), `given` importati esplicitamente (`XCodecs.given`). Gli import
inutilizzati sono errori di compilazione.

## Organizzazione dei file

- Layout per bounded context: `customer`, `hr` (+ `hr.calendar`), `work`
  {`order`, `manufacturing`, `task`}, `planning`, `warehouse` {`material`,
  `supplier`, `deliverynote`}. Codice trasversale: `time/`, `TextInput`,
  `service/{http,auth,codecs,registry,outbox}`.
- **Un tipo principale per file**, file chiamato come il tipo. Il companion
  sta nello stesso file.
- Sottopackage `events/` per gli eventi; `scheduled/` per le entità istanziate
  in un ordine.
- Nomi dei file per ruolo (si trovano per suffisso):

| Ruolo | Modulo | Nome |
|---|---|---|
| Stato + decisioni event-sourced | domain | `XAggregate` |
| Router edomata (Command/Notification) | domain | `XService` |
| Errori di dominio | domain | `XError` |
| Eventi persistiti | domain | `events/XEvent` |
| Identificatore | domain | `XId` (opaque type) |
| Value object / record | domain | `X`, `XInfo` |
| Backend + letture | service | `XApp` |
| Endpoint tapir + DTO + logica | service | `XHttpApi` (DTO grandi: `XDtos`) |
| Codec circe di un contesto | service | `codecs/<Context>Codecs` |
| Schema versionato del journal | service | `codecs/XEventSchema` |
| Reazioni cross-context | service | `XConsumer` / `XReconciler` / `XScheduler` |
| Stato puro di un form / logica estratta | frontend | `XForm`, `XDrafts`, … |
| Pagina/componente Laminar | frontend | `XFormView`, `XPage`, `XTab` |

## Nomi

- Tipi `PascalCase`, membri `camelCase`, niente prefissi/suffissi ungheresi.
- Eventi al **passato** (`SupplierCreated`, `TaskAdvanced`); comandi
  all'**imperativo** (`Create`, `Update`, `Delete`); errori come **fatto**
  (`SupplierNotFound`, `OrderAlreadyCompleted`).
- Smart constructor: `createX(...)`: ValidatedNec.
- Conversioni ai confini: `toDomain` (request → dominio), `fromDomain`
  (dominio → response), `fromResponse` (DTO → stato form, frontend).
- Codici `ApiError`: kebab-case stabile (`supplier-in-use`): sono contratto col client.

## Tipi

- `final case class` per i record, `enum ... derives CanEqual` per somme e
  stati. Ogni tipo confrontato con `==` ha `CanEqual` (il compilatore lo esige
  con `-language:strictEquality`). Un `given CanEqual` che sembra inutilizzato
  non va rimosso.
- Identificatori: `opaque type XId = UUID` con `apply`, `extension value` e
  `given CanEqual` (vedi `SupplierId`). Mai `UUID` nudi nel dominio.
- Vincoli con iron: `type XName = DescribedAs[Not[Empty], "messaggio italiano"]`
  e campi `String :| XName`. Per value object con aritmetica:
  `object T extends RefinedType[Base, C]` (vedi `TaskDuration` in `Task.scala`, `Quantity`/`UnitPrice` in `Quantities.scala`).
- Default negli argomenti **solo** nelle case class, mai sui `def`: se servono
  varianti, fai overload espliciti.
- Niente `var` nel dominio e nel service; nel frontend lo stato mutabile è `Var`.

## Null, cast, eccezioni

- `-Yexplicit-nulls`: l'interop Java/JS restituisce `T | Null`, quindi usa `.nn`
  al confine (`trim.nn`, `toLowerCase(Locale.ROOT).nn`, `UUID.fromString(s).nn`).
  Un `.nn` superfluo è il warning E216, quindi un errore: togli quelli che il
  compilatore segnala.
- Vietati `null`, `asInstanceOf`, `isInstanceOf`, `return`, `final val`, i
  val-pattern (`val (a, b) = ...` fuori dai for). Restringi con il pattern matching.
- `throw` non si usa (convenzione, il codice ne ha zero): errori come valori.
  Al confine effettuale: `IO.raiseError` solo per guasti davvero imprevisti.
- Stringhe case-insensitive: sempre con `Locale.ROOT`.

## Documentazione e lingua

- **Scaladoc in inglese** su ogni tipo e metodo pubblico, in stile `/** ... */`
  con asterischi. Spiega il *perché* e le invarianti, non ripetere la firma.
  Nei link usa `[[Tipo]]`. Gli aggregati documentano il ciclo di vita
  (vedi `SupplierAggregate`).
- **Testo per l'utente in italiano**: copy della UI, messaggi `DescribedAs`,
  messaggi `ApiError` restituiti al client. Summary/tag OpenAPI in inglese.
- Commenti `//` solo per il non-ovvio (un workaround, un vincolo esterno).
