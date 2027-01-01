---
paths:
  - "domain/**/*.scala"
  - "service/**/*.scala"
---

# Pattern funzionali

Architettura *functional core, imperative shell*: `domain` è il core puro e
deterministico, `service` è lo shell che esegue gli effetti e poi interpreta le
decisioni del dominio.

## Totalità

- Ogni funzione è totale. Niente `.get` su `Option`, `.head`/`.last`/`.apply(i)`
  su collezioni, `Map.apply`, `.reduce` senza un'invariante dimostrata a vista.
  Usa `headOption`, `get(k)` → `Option`, `NonEmptyList`/`NonEmptyChain`, `reduceOption`.
- `match` esaustivi sulle enum. Niente `case _` che inghiotte casi futuri
  quando il tipo è un'enum nostra: elenca i casi (vedi `SupplierService.Delete`:
  `case SupplierAggregate.Empty | SupplierAggregate.Active(_) => App.unit`).
  Il `case _` è accettabile solo nel `decide` per "ogni altro stato → reject".
- L'aritmetica su valori raffinati satura o resta nel dominio del vincolo (vedi
  `TaskDuration`): il fold e il planner non falliscono mai.

## Errori come valori

| Situazione | Tipo |
|---|---|
| Validare input raccogliendo **tutti** gli errori | `ValidatedNec[String, A]` con `(…).mapN(A.apply)` |
| Decisione di un aggregato | `Decision[XError, XEvent, XAggregate]` |
| Invariante su uno stato (post-fold) | `ValidatedNec[XError, S]` (`mustBeActive`) |
| Esito di un comando nel service | `IO[Either[XError, Unit]]` |
| Esito di un endpoint | `IO[Either[ApiFailure, A]]` |
| Decodifica JSON | `Decoder.Result[A]` |

- Gli errori di dominio sono un'enum chiusa per aggregato, con un caso documentato
  per ogni motivo di rifiuto. Mai stringhe come errori di dominio (le stringhe
  vanno bene solo per i messaggi di validazione dell'input, già in italiano).
- `Validated` per accumulare (campi indipendenti), `Either`/`flatMap` per
  sequenziare (un passo dipende dal precedente). Converti con `.toEither` al confine.
- La mappatura `XError → ApiFailure` è un `match` esaustivo in `XHttpApi.failure`.

## Combinatori

- `cats.syntax.all.*`: `mapN`, `traverse`, `sequence`, `flatTap`, `>>`, `*>`,
  `void`, `bimap`, `leftMap`, `asLeft`/`asRight`, `validNec`/`invalidNec`,
  `Validated.condNec`, `whenA`/`unlessA`.
- `Option.when(cond)(a)` / `Option.unless` al posto di `if ... Some ... else None`.
- `for` comprehension per le catene monadiche con più di due passi; niente `val`
  nel `for` se non servono (scalafix `NoValInForComprehension`).
- `fold`/`foldLeft` espliciti solo quando nessun combinatore esprime l'intento.
- Optics monocle (`import monocle.syntax.all.*`, poi `x.focus(_.a.b).modify(f)` / `.replace(v)`)
  per gli aggiornamenti annidati; `copy` per quelli a un livello.

## Determinismo e tempo

- Il dominio **non legge mai** orologio o RNG. `now`/`today` e gli id entrano
  come parametri. Nel router `XService` l'ora è quella del comando:
  `App.read.flatMap(ctx => App.decide(decision(ctx.state, BusinessCalendar.day(ctx.command.time))))`
  (vedi `MaterialService`, `OrderService`). Lo shell `service` la timbra con
  `IO.realTimeInstant` (`EntityCommands`); gli id vengono da `IO.randomUUID`;
  l'ora aziendale da `PlanningClock`.
- Il fold (`transition`) usa solo i dati degli eventi, quindi il replay è
  deterministico.
- Giorni di calendario: `LocalDate` con estremi inclusivi, confrontati per giorno.
  Istanti: `ZonedDateTime` tramite gli helper di `time/DateTimes`. L'ora aziendale
  (`Europe/Rome`) viene solo da `PlanningClock`, mai `now()` nel fuso del server.
- Serializzazione delle date: solo `CommonCodecs.formatDateTime`/`parseDateTime`
  (`…ss.SSSXXX`). Mai `toString`.

## Effetti (solo `service`)

- `IO` e `Resource[IO, _]`. Risorse acquisite nel `build` dell'`XApp` e composte
  nel `Main`/`ApiServer`. Concorrenza con `Ref`, `Deferred`, `Supervisor` e fibre.
  Niente `Future`, niente `unsafeRun*` fuori da `Main` e dai test.
- Chiamate bloccanti (file Excel, I/O) su `IO.blocking`.
- Log con log4cats (`Slf4jLogger`), mai `println`.
- Retry/idempotenza: i comandi ricalcolabili usano un command id deterministico
  (`EntityCommands.dispatchAs`), così un reinvio viene gestito una volta sola.
