---
name: verify
description: Run the rstmanager definition-of-done gate (house-rule guard, scalafix, scalafmt, compile and tests of the touched modules, or exact CI parity) and fix what it reports. Use before declaring any code change finished, before committing, or when asked to check/verify/validate the build.
---

# Verifica (definition of done)

1. `scripts/check.sh`: guardia delle regole su tutto il repo, poi `scalafixAll`,
   `scalafmtAll`, `scalafmtSbt` e `test` **solo dei moduli toccati** rispetto
   al merge-base con `master` (domain → domain + service; build → tutto).
   - Iterazione veloce: `scripts/check.sh --quick` (guardia + `Test/compile`, senza test).
   - Prima della PR: `scripts/check.sh --ci` (solo controlli, nessuna correzione,
     gli stessi comandi della CI).
2. Leggi gli errori e correggi la **causa**:
   - `E216` (`.nn` superfluo): togli il `.nn`;
   - "unused import/parameter": togli l'import, o usa il parametro se era un bug;
   - manca `CanEqual`: `derives CanEqual` sul tipo, non un workaround;
   - test golden rotto: la forma persistita è cambiata, quindi skill
     `evolve-event-schema`. La fixture non si modifica.
3. Mai `@nowarn`, mai flag o regole scalafix indeboliti, mai test disattivati
   per far passare la build. Se un controllo sembra sbagliato, fermati e dillo
   all'utente.
4. Riporta con precisione cosa hai eseguito e l'esito. Se un passo è stato
   saltato (es. nessun test frontend per mancanza di Node), dillo.

Nota: `sbt` a freddo impiega ~1 min a partire. Per più verifiche di fila dentro
una sessione interattiva conviene `sbt -client "<task>"` (server sbt già avviato).
