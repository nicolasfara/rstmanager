---
paths:
  - "domain/**/*.scala"
---

# Modulo `domain`: aggregati event-sourced (edomata)

Puro: niente `IO`, I/O, orologio o RNG, e nessuna dipendenza da `service`.
**Slice di riferimento**: `warehouse/domain/supplier/` (la più piccola e pulita).
Per logica più ricca: `work/domain/order/` (`OrderOperations`, `OrderService`).

## Anatomia di un aggregato

```
<context>/domain/<agg>/
  XId.scala          opaque type XId = UUID  (+ apply, extension value, given CanEqual)
  X.scala            record + smart constructor createX(...): ValidatedNec[String, X]
  XError.scala       enum XError derives CanEqual, un caso documentato per rifiuto
  events/XEvent.scala enum XEvent derives CanEqual, verbi al passato, PERSISTITO
  XAggregate.scala   enum di stato + comandi-decisione + companion DomainModel
  XService.scala     object XService extends XAggregate.Service[Command, Notification]
```

### `XAggregate`

- Lo stato è un'enum del ciclo di vita, tipicamente `Empty | Active(x) |
  Deleted(x)` (soft delete: lo storico resta leggibile). Modella gli stati
  davvero diversi come casi distinti (`InProgressOrder`, …), non come flag.
- Ogni comando è un metodo sullo stato che restituisce
  `Decision[XError, XEvent, XAggregate]`:

  ```scala
  def update(x: X): Decision[XError, XEvent, XAggregate] = this.decide {
    case Active(_) => Decision.accept(XUpdated(x))
    case _ => Decision.reject(XNotFound)
  }.validate(_.mustBeActive)
  ```

- **Le invarianti si verificano nella decisione**: in `decide` (precondizioni
  sullo stato corrente e sul comando) e con `.validate(...)` sullo stato
  *ripiegato* dopo gli eventi accettati. Gli helper `mustBeX:
  ValidatedNec[XError, S]` sono `private`.
- Il companion `object XAggregate extends DomainModel[XAggregate, XEvent, XError]`
  definisce `initial` e `transition`. **Il fold accetta ogni evento già
  persistito**: nessuna nuova regola nel fold, nessun orologio, solo i dati
  dell'evento. Un evento incompatibile con lo stato produce `invalidNec`, mai
  un'eccezione.
- Regole complesse vanno in funzioni pure separate (`XOperations`,
  `XDependencies`), chiamate dalla decisione e testate a parte.

### `XService`

```scala
object XService extends XAggregate.Service[XService.Command, XService.Notification]:
  enum Command derives CanEqual:     // imperativo
    case Create(x: X)
  enum Notification derives CanEqual: // il contratto verso gli altri contesti
    case XChanged(id: XId)
  def apply[F[_]: Monad]: App[F, Unit] = App.router {
    case Command.Create(x) =>
      mustTargetOwnStream(x.id) >> App.state.decide(_.create(x)).void >> App.publish(Notification.XChanged(x.id))
  }
```

- Quando il comando porta un id, `mustTargetOwnStream` rifiuta se l'id dello
  stream non coincide (`XIdMismatch`).
- Serve `now`/`today`? `App.read.flatMap(ctx => App.decide(decision(ctx.state,
  BusinessCalendar.day(ctx.command.time))))`.
- Le **notification** sono l'unica cucitura tra contesti: pubblica ciò che
  gli altri contesti devono sapere (ricalcolo planning, riconciliazione
  magazzino). Aggiungerne una è una modifica persistita (outbox): vedi
  `event-schema.md`.
- Dopo `decide` i casi si elencano esaustivamente (niente `case _` che nasconde
  stati nuovi).

## Value object e validazione

- Smart constructor da input grezzo: normalizza con `TextInput.trimmed` /
  `TextInput.normalized` (vuoto → `None`), raffina con
  `refineValidatedNec[C]`, accumula con `(…).mapN(X.apply)`.
- Messaggi dei vincoli in italiano, dentro `DescribedAs[..., "..."]`: arrivano
  all'utente così come sono.
- `applyUnsafe` solo dove l'invariante è garantita localmente e in modo
  evidente (somma saturata già limitata, costante), con un commento se non è ovvio.
- Date: `LocalDate` per i giorni (estremi inclusivi), `ZonedDateTime` per gli
  istanti, helper in `time/DateTimes` e `warehouse/domain/BusinessCalendar`.

## Servizi di dominio (non aggregati)

Calcoli puri su più aggregati (`planning/SchedulingService`,
`OrderFeasibilityService`, `warehouse/domain/WarehouseReports`, le
`*Reconciliation`): funzioni totali da dati immutabili a risultati, senza stato
né effetti. Il service li alimenta e ne persiste l'esito.

## Cosa NON fare

- Leggere lo stato di un altro aggregato dentro una decisione: passalo come
  parametro del comando (già letto dal service) oppure reagisci a una notification.
- Aggiungere al fold un controllo che renderebbe illeggibili eventi storici.
- Cambiare forma, nome o significato di un caso di `XEvent`, di un campo o di
  un vincolo iron usato da un evento senza seguire la skill `evolve-event-schema`.
