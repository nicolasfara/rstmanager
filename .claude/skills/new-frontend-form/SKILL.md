---
name: new-frontend-form
description: Build a create/edit form page and list tab in the rstmanager Laminar SPA following the XForm (pure state) / XFormView (Laminar) / XTab (searchable, paginated list) pattern, with DTO mirror, ApiClient methods, AppBus ticks, DraftGuard, FormTouch and a Scala.js spec. Use when adding or reworking a CRUD page or form in frontend/.
---

# Form + lista nel frontend

Modello: `ui/warehouse/SupplierForm.scala`, `SupplierFormView.scala`,
`SuppliersTab.scala` (e `SupplierFormSpec` nei test). Leggili prima di iniziare.
Regole in `.claude/rules/frontend.md`.

## Passi

1. **DTO** nel modulo `shared` (`shared/src/.../api/XDtos.scala`, riesportato
   da `Dtos`): `XRequest`/`XResponse` più i codec circe, usati sia dal backend
   sia dal frontend. I campi aggiunti in seguito vanno resi tolleranti
   (Option/default). Test di decodifica in `api/XDtosSpec` se la forma non è banale.
2. **ApiClient**: metodi raggruppati (`pageOfX`, `getX`, `createX`, `updateX`,
   `deleteX`, e `allX` solo se un selettore ha bisogno di tutte le righe)
   con `get`/`post`/`put`/`deleteUnit` e `jsonBody`. Mai `dom.fetch` altrove.
3. **AppBus**: un `xVersion`/`xTicks`/`mutatedX()` se il dominio è nuovo. Se la
   mutazione fa ricalcolare il planning o il magazzino, aggiungi i settle tick
   come in `mutatedOrders`.
4. **`XForm` (puro)**: `enum Field`, `fieldId`, `final case class State(editingId: Option[UUID], ...)`
   con tutti i campi `String` come nell'input, `request` (trim, vuoto → `None`
   via `FormText.optional`), `issues: List[FieldIssue[Field]]` che rispecchiano i
   vincoli del dominio, `empty` e `fromResponse`.
5. **`XFormSpec`**: `request` normalizza, `issues` per campo, round-trip
   `fromResponse(resp).request`.
6. **`XFormView`**: `enum Target { New; Edit(x) }`, `Var(initial)`, `DraftGuard`,
   `FormTouch`, `submitting`/`error`, sezioni con `Components.field`, barra azioni
   sticky, al successo toast `Notifications` + `AppBus.mutatedX()` + `onExit()`,
   gestione di `gone` (entità eliminata da altri, da `Components.deletedMeanwhile`).
7. **`XTab`/`XPage`**: `pagedLoadable(AppBus.xTicks, pager.query(...))` su
   `ApiClient.pageOfX`, `searchBox`, ordinamento per colonna con `TableSort.remote`,
   `pagedRows` per righe, stato vuoto e pager (ricerca e colonne stanno in `XList`,
   modulo `shared`), azioni con `roleGated(Role.Admin)`, il form aperto al posto
   della lista (`SubView`), eliminazione confermata con `Dialogs`.
8. Navigazione: registra la pagina o il tab dove vivono i fratelli (`App.scala`,
   `WarehousePage`, …).

## Verifica

- `sbt frontend/test` e `scripts/check.sh`.
- Nel browser (`sbt ~fastLinkJS` + `npm run dev`, http://localhost:3333):
  creazione, modifica, validazione (blur e submit), uscita con modifiche non
  salvate, eliminazione, lista vuota, ricerca senza risultati. Per un audit di
  usabilità affidati all'agente `ux-designer`.
