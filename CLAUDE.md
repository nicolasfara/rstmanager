# rstmanager: guida per agenti e sviluppatori

Gestionale event-sourced di un'azienda italiana che produce coperture per
barche: clienti, ordini, catalogo lavorazioni, personale e calendario,
pianificazione della produzione, magazzino (materiali, fornitori, DDT).

## Architettura in 30 secondi

Quattro moduli sbt, un package per bounded context:
`customer`, `hr` (+ `hr.calendar`), `work` {`order`, `manufacturing`, `task`},
`planning`, `warehouse` {`material`, `supplier`, `deliverynote`}.

- **`domain`**: core puro (niente `IO`/I/O/orologio/RNG). Aggregati edomata,
  eventi, errori, tipi raffinati iron, servizi di dominio. Non dipende mai da `service`.
- **`service`**: shell impuro. cats-effect, http4s + tapir, skunk (Postgres),
  backend edomata, auth Keycloak, codec/schema dei journal, consumer e scheduler.
- **`shared`** (`sharedJvm` + `sharedJs`): i DTO dell'API con i codec circe,
  scritti una volta e compilati per JVM e Scala.js (`shared/src`, package
  `io.github.nicolasfara.rstmanager.api`). Solo dati e circe, niente dominio.
- **`frontend`**: Scala.js + Laminar. Non dipende dai moduli JVM, ma usa i DTO
  di `sharedJs`. Package `io.gitbub.…` (grafia intenzionale).

Dipendenze sempre verso l'interno: `service → domain`, `service → shared`,
`frontend → shared`. Notification edomata →
outbox → consumer sono l'unica cucitura tra contesti.

## Dove sono le regole

Le regole di dettaglio sono in `.claude/rules/` e si caricano da sole quando
tocchi il layer corrispondente. Leggile prima di scrivere codice in un layer nuovo per te:

| File | Contenuto |
|---|---|
| `scala-style.md` | formattazione, import, organizzazione e nomi dei file, tipi, null/cast, lingua dei commenti e della UI |
| `functional-patterns.md` | totalità, errori come valori, combinatori, tempo e determinismo, effetti |
| `domain.md` | anatomia di un aggregato (`XAggregate`/`XService`/`XError`/`XEvent`), invarianti, value object |
| `service.md` | `XApp`, `XHttpApi`, ruoli, codec, reazioni cross-context, persistenza |
| `shared.md` | modulo `shared`: DTO e codec dell'API condivisi, riesportazione ed extension nel service |
| `event-schema.md` | schema append-only: versioni, upcaster, fixture golden, matrice delle modifiche |
| `frontend.md` | stratificazione `Dtos`/`ApiClient`/`AppBus`/`XForm`/`XFormView`, regole Laminar |
| `testing.md` | cosa testare e dove, fixture deterministiche |
| `workflow.md` | branch, Conventional Commits, PR, **definition of done** |

Slice di riferimento da copiare: **Supplier** (`warehouse/domain/supplier`,
`warehouse/service/Supplier*`, `ui/warehouse/Supplier*`).

## Skill e agenti

- Skill (`.claude/skills/`): **`new-aggregate`** (vertical slice completa),
  **`evolve-event-schema`** (ogni modifica a eventi/notification/codec persistiti),
  **`new-frontend-form`** (form + lista), **`verify`** (definition of done).
- Agenti (`.claude/agents/`): **`scala-fp-ddd`** (domain e service, design e
  review), **`scala-laminar-frontend`** (UI, reattività, ApiClient),
  **`ux-designer`** (audit di usabilità nel browser e fix).

## Comandi

- `scripts/check.sh`: definition of done sui moduli toccati (fix lint/format + test).
  `--quick` solo compilazione; `--ci` uguale alla CI.
- `sbt <module>/test`, `sbt "domain/testOnly *XTest"`: test mirati.
- `python3 .claude/hooks/scala_guard.py --all`: controllo rapido delle regole del repo.
- Frontend dev: `sbt ~fastLinkJS` + `npm run dev` → http://localhost:3333.
- Stack completo: `docker compose up --build` (Postgres, backend, nginx, Keycloak);
  dati demo: `scripts/dev-seed.sh`. Dettagli e utenti di test in `README.md`.

## Regole d'oro (non negoziabili)

1. Build con `-Werror -Wunused:all -Yexplicit-nulls -Wsafe-init
   -language:strictEquality` e scalafix `DisableSyntax`: niente `null`, cast,
   `isInstanceOf`, `throw`, `return`, `final val`, default args sui `def`.
   Ogni tipo confrontato con `==` ha `CanEqual`; `.nn` al confine Java/JS (e
   non dove è superfluo: E216). Mai `@nowarn` o regole indebolite.
2. Il dominio non legge orologio né RNG: `now` arriva dall'ora del comando
   (`context.command.time`), il fold usa solo i dati degli eventi.
3. Le invarianti stanno nelle decisioni (`decide` + `.validate`), non nel fold:
   il fold accetta ogni evento già persistito.
4. Eventi, notification e codec persistiti sono **append-only**: bump di
   versione + upcaster + fixture golden nuove. Le fixture esistenti non si
   toccano mai (un hook lo impedisce).
5. Date: `LocalDate` per i giorni (estremi inclusivi), `ZonedDateTime` con
   `time/DateTimes` per gli istanti, JSON solo via `CommonCodecs` (`…ss.SSSXXX`),
   mai `toString`. L'ora aziendale (`Europe/Rome`) viene solo da `PlanningClock`.
6. Ricalcolo del planning: event-driven + consolidamento giornaliero alle 05:00
   (`PlanningDailyScheduler`, un command id al giorno) + recupero all'avvio e
   prima di servire la board (`PlanningFreshnessGuard`). **Mai** polling periodico.
7. Testo per l'utente in italiano; Scaladoc, commenti, commit e nomi in inglese.

## Hook attivi (`.claude/settings.json`)

- **PostToolUse** `scala_guard.py`: dopo ogni modifica a un `.scala` segnala in
  millisecondi le violazioni delle regole 1, 2 e 5 e del package `gitbub`, senza
  aspettare sbt. Se scatta, correggi la causa.
- **PreToolUse** `golden_guard.py`: blocca modifiche e sovrascritture delle
  fixture golden esistenti.
