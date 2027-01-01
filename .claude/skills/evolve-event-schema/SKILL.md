---
name: evolve-event-schema
description: Safely change a persisted event, notification, or event-embedded value object in rstmanager (add/rename/remove a field or case, change units or meaning, tighten an iron constraint) with schema version bump, upcaster, and append-only golden fixtures. Use whenever a change touches domain/**/events/**, a type stored inside an event, an XService.Notification, or a codec in service/**/codecs/**.
---

# Evolvere uno schema persistito

Regole di fondo: `.claude/rules/event-schema.md`. Le righe del journal non si
riscrivono mai: ogni release legge **tutte** le versioni passate.

## 1. Classifica la modifica

Individua la famiglia (`XEvent` → `service/.../codecs/XEventSchema.scala`,
fixture in `service/src/test/resources/golden/x-events/`) e usa la matrice di
`event-schema.md`:

- **Nessun bump**: un caso nuovo, oppure un campo opzionale che il codec
  tollera se manca. Vai al punto 4.
- **Bump**: un campo obbligatorio nuovo, una rinomina, un cambio di unità o un
  vincolo più stretto. Continua dal punto 2.
- **Cambio di significato**: crea un caso nuovo, non modificare quello esistente.
- **Rimozione**: fermati e parlane con l'utente. Il caso deve restare decodificabile.

Tipo incluso in più famiglie (es. un value object usato da eventi diversi)?
Cerca ogni famiglia che lo serializza (`rg -l TipoX service/src/main/scala/**/codecs`)
e fai un bump su ognuna.

## 2. Bump e upcaster (`XEventSchema`)

1. `currentVersion` N → N+1.
2. `upcasters += N -> Upcasts.<helper>(N, ...)`:
   - campo nuovo: `Upcasts.addFieldWhere(N, <predicato sull'oggetto>, "campo", <Json di default>)`;
   - rinomina: `Upcasts.rename(N, Map("VecchioTag" -> "NuovoTag"), Map("vecchio" -> "nuovo"))`;
   - conversioni: un upcaster dedicato in `Upcasts` con il suo `UpcastsTest`.
3. Se le righe senza versione possono avere la forma nuova, aggiorna `legacyVersion`.
4. Aggiungi la voce "vN+1: …" allo Scaladoc dell'oggetto (vedi `OrderEventSchema`).

## 3. Fixture golden (append-only, un hook blocca le modifiche)

1. **Non toccare** le fixture `vN-*` esistenti.
2. Per ogni caso la cui forma scritta cambia, crea `vN+1-<case>.json`.
3. Nel test `XEventSchemaTest`:
   - `current`: le nuove `vN+1-*` più le `vN-*` dei casi la cui forma non è cambiata
     (restano correnti; la suite controlla che si riscrivano identiche, quindi se
     falliscono la forma è cambiata e serve una `vN+1`);
   - `legacy`: `("vN-<case>", "vN+1-<case>")` per ogni fixture superata.
4. `sbt "service/testOnly *XEventSchemaTest *UpcastsTest"`.

## 4. Caso o campo opzionale nuovo (senza bump)

- Codec tollerante: il campo manca → `None`/default (vedi i codec tolleranti in
  `WorkCodecs`).
- Fixture nuova `vN-<nuovo-case>.json` in `current`. Se la forma di un caso
  esistente cambia anche solo per un campo opzionale valorizzato, aggiungi una
  fixture che lo mostri e lascia quella vecchia: deve continuare a decodificare.

## 5. A valle

- Fold (`transition`): deve accettare anche i valori di default introdotti
  dall'upcaster.
- DTO/frontend: se il dato arriva alla UI, aggiungilo al DTO in `shared/`
  con una decodifica tollerante (Option o default + `withDefaults`).
- Prima del deploy: `JournalCheck` su una copia del DB di produzione (README,
  "Pre-deploy journal check").
- Nella PR, scrivi esplicitamente: "schema X vN → vN+1, upcaster …, nessuna
  fixture esistente modificata".
