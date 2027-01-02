---
paths:
  - "frontend/**"
---

# Modulo `frontend`: Scala.js + Laminar

Package `io.gitbub.nicolasfara.rstmanager` (la grafia `gitbub` è voluta, non
"correggerla"). Per il lavoro non banale usa l'agente `scala-laminar-frontend`;
per l'usabilità `ux-designer`. **Riferimento**: `ui/warehouse/SupplierForm.scala`
+ `SupplierFormView.scala` + `SuppliersTab.scala`.

## Stratificazione

```
shared/…/api/*Dtos     DTO dell'API e codec circe, condivisi col backend (modulo `shared`)
api/ApiClient.scala   unico punto che parla HTTP: Future[Result[A]], dedup, cache, 401
ui/AppBus.scala       tick per dominio: l'unico meccanismo di refresh
ui/XForm.scala        stato PURO del form (State, request, issues, fromResponse): niente Var né DOM
ui/XFormView.scala    rendering Laminar del form: Var(state), DraftGuard, FormTouch
ui/XTab|XPage.scala   lista + ricerca + paginazione, apertura del form al posto della lista
ui/Components.scala   primitive condivise (card, field, input, modal, loadable, renderResult, …)
```

## Regole

- **Logica fuori dai componenti**: derivazioni, validazioni e mappature DTO
  stanno in oggetti puri (`XForm`, `XDrafts`, `PlanningFilter`, …) con una
  `XSpec`. Nella View resta solo il binding.
- **Dati remoti**: `Components.loadable(AppBus.xTicks)(() => ApiClient.getX(id))`
  + `renderResult` (per le liste vedi sotto). Ricarica sul posto, senza spinner che lampeggia.
- **Dopo una mutazione riuscita**: `AppBus.mutatedX()` del dominio toccato.
  Order, employee e calendar fanno già partire da soli i settle tick di planning e
  warehouse, perché il backend ricalcola in modo asincrono. Niente polling nuovo
  per pagina: usa i tick.
- Unica eccezione voluta: `PlanningPage` ha un poll silenzioso in sola lettura
  (15 s, isolato su `pollTick`, attivo solo mentre la pagina è montata) per
  mostrare i ricalcoli fatti da altri utenti o dal consolidamento delle 05:00.
  Non legge altro che il piano e non avvia mai un ricalcolo (quello resta solo
  event-driven e giornaliero nel backend). Non copiarlo altrove senza motivo.
- Una pagina si abbona **solo** ai tick dei domini che mostra.
- Input **controllati**: `controlled(value <-- sig, onInput.mapToValue --> var)`
  tramite `Components.textInput`/`selectInput`/…
- Form: validazione lato client che rispecchia i vincoli del dominio (stesso
  pattern regex e stesso messaggio in sostanza), errori sotto il campo dopo il
  blur o dopo il submit (`FormTouch`), focus sul primo errore, `DraftGuard` per
  le modifiche non salvate, barra azioni sticky.
- Liste di record (modello: `SuppliersTab`; con filtri: `OrdersPage`), paginate
  dal server: `Pagination.query` + `TableSort.remote` compongono la richiesta,
  `Components.pagedLoadable` la invia (con debounce) a `ApiClient.pageOfX`,
  `ShownPage.answering` ricorda se c'era una ricerca e `Components.pagedRows`
  mostra righe, stato vuoto e pager. Una pagina non è la lista intera: non usarla
  come lookup per id né per decidere che un record non esiste più. Per quello si
  rilegge il record per id: `Components.deletedMeanwhile(tick, editingId)(ApiClient.getX)`
  con `DraftGuard.trackGone`.
- Chi ha bisogno di tutte le righe (selettori, tabellone) usa `ApiClient.allX`,
  che segue le pagine con `PagedReads.all`: l'API non ha endpoint per la lista
  intera.
- Righe già in memoria (report, righe di un piano o di un form): `TableSort` +
  `Pagination.view` o `Components.searchedPages`. Campi cercabili (`ListSearch`),
  ricerca (`SearchTerms`) e ordinamento (`Sorting`) stanno in `shared`, `api.list`.
- Errori: tutto confluisce in `ErrorCenter` e si mostra con
  `Components.errorBanner`. Le conferme con `Notifications` (toast) e `Dialogs`.
- Il role gating (`Components.roleGated`) è **cosmetico**: l'autorizzazione vera
  è sul server.
- Copy in italiano, tono sobrio e professionale. Date mostrate con `Formats` /
  `DayText`; le date ISO del backend si troncano con `take(10)` (ecco perché il
  formato JSON non deve cambiare).
- Interop JS: facade `@js.native trait`, mai cast. `CanEqual` per i tipi condivisi
  in `Equality.scala`; per i tipi JS senza istanza, confronto via `toString`.
- Styling: utility Tailwind e token condivisi di `Components` (`btnPrimary`,
  `btnGhost`, …). Nessuna nuova scala di colori ad hoc.

## Comandi

- `sbt frontend/test`, `sbt frontend/fastLinkJS`
- Dev: `sbt ~fastLinkJS` + `npm run dev` → http://localhost:3333 (proxy `/api`, `/auth`).
