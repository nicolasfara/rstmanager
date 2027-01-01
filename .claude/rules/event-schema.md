---
paths:
  - "domain/**/events/**"
  - "domain/**/*Service.scala"
  - "service/**/codecs/**"
  - "service/src/test/resources/golden/**"
  - "shared/src/**/api/**"
---

# Schema persistito: eventi, notification, DTO

I journal non si riscrivono mai. Ogni release deve leggere **ogni riga mai
scritta**. Sono schema append-only: gli eventi (`XEvent`), le notification
nell'outbox (`XService.Notification`), i value object contenuti negli eventi, i
vincoli iron dei loro campi e il formato delle date.

## Come funziona (`service/codecs/EventSchema.scala`)

- Riga: `{"version": N, "event": {"<Tag>": data}}` (le righe pre-versioning
  sono `{"<Tag>": data}` e `legacyVersion` ne deduce la versione).
- In lettura: `upcasters(n)` porta una envelope da vN a vN+1, un passo alla
  volta fino a `currentVersion`, poi decodifica con il codec derivato.
- Helper pronti in `Upcasts`: `rename(version, tags, keys)`,
  `addFieldWhere(version, where, key, default)`, `hoursToMinutes`.
- Ogni famiglia ha una suite `XEventSchemaTest extends JournalGoldenSuite` con
  fixture in `service/src/test/resources/golden/<x>-events/`. Verifica che le
  fixture correnti si riscrivano identiche, che le legacy decodifichino come la
  controparte corrente e che ogni caso abbia una fixture.

## Matrice delle modifiche

| Modifica | Serve bump di versione? | Cosa fare |
|---|---|---|
| Nuovo caso di evento | No | Fixture `vN-<case>.json` nuova + aggiungila a `current` |
| Nuovo campo `Option` / con default in decodifica | No se il codec tollera l'assenza | Fixture nuova con il campo; le vecchie restano valide |
| Nuovo campo obbligatorio | **Sì** | Upcaster `addFieldWhere` con default; fixture vN+1 |
| Rinomina di campo o caso | **Sì** | Upcaster `rename`; fixture vN+1 |
| Cambio di unità o significato | **Sì** (o nuovo caso) | Upcaster che converte; un significato nuovo è un caso nuovo |
| Vincolo iron più stretto | **Sì** | Upcaster che ripara i valori che ora sarebbero rifiutati |
| Rimozione di un caso o campo | Evitala | Deprecalo; il caso deve restare decodificabile |

Procedura completa: skill **`evolve-event-schema`**.

## Regole d'oro

- Le fixture golden **non si modificano e non si cancellano** (un hook lo
  impedisce). Con un bump, quelle correnti diventano legacy in `legacy` e se ne
  aggiungono di nuove.
- Documenta ogni versione nello Scaladoc dell'`XEventSchema` (vedi
  `OrderEventSchema`: "v1: … v2: …").
- Date sempre con `CommonCodecs` (`…ss.SSSXXX`), mai `toString`: anche un solo
  millisecondo in forma diversa rompe il round-trip byte per byte.
- DTO HTTP (modulo `shared`, una sola definizione per backend e frontend):
  aggiungere campi è sicuro se sono `Option` o hanno un default decodificato
  (`ConfiguredCodec.derived(using withDefaults)`), perché una SPA aperta da prima
  del deploy riceve le risposte nuove e il backend riceve richieste vecchie.
  Rinominare o rimuovere un campo rompe i client già caricati: evitalo o
  aggiungi il nuovo accanto al vecchio.
- Prima del deploy di uno schema nuovo: `JournalCheck` su una copia del DB.
