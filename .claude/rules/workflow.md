# Workflow: branch, commit, PR, definition of done

## Branch e commit

- Si lavora su un branch da `master`, mai direttamente su `master`:
  `feat/<slug>`, `fix/<slug>`, `refactor/<slug>`, `chore/<slug>`.
- Conventional Commits, in inglese, all'imperativo, con lo scope del contesto:
  `feat(orders): …`, `fix(planning): …`, `refactor(time): …`,
  `chore(build|deps|deploy): …`. Scope usati: `orders`, `planning`,
  `warehouse`, `hr`, `customers`, `frontend`, `keycloak`, `service`, `time`,
  `build`, `deps`, `deploy`.
- Il soggetto descrive l'effetto per l'utente o per il codice
  ("duplicate an order into a prefilled new one"), non il file toccato.
- Una PR per feature, con titolo nella stessa forma del commit (squash-merge
  → un commit per PR su `master`). Nella descrizione: cosa e perché,
  compatibilità dello schema (eventi/DTO), come è stata verificata.

## Definition of done

1. La vertical slice è completa: dominio → DTO in `shared` → app/http → ApiClient →
   UI → test (vedi la skill `new-aggregate` per l'ordine).
2. `scripts/check.sh` è verde: guardia delle regole, scalafix, scalafmt e test
   dei moduli toccati. Prima della PR: `scripts/check.sh --ci` (come la CI).
3. Modifiche allo schema persistito: seguita la skill `evolve-event-schema`,
   fixture nuove aggiunte e nessuna vecchia toccata.
4. Nuovo comportamento documentato (Scaladoc; README/`docs/_docs` se cambia un
   flusso o il deploy).
5. Niente dipendenze nuove, moduli ristrutturati o `.scalafix.conf` /
   `.scalafmt.conf` / flag del compilatore indeboliti senza dirlo esplicitamente.

## Cose da non fare mai

- Disattivare un warning, `@nowarn`, o allentare scalafix per far passare la build.
- Modificare o cancellare fixture golden, rinominare tabelle o journal.
- Introdurre polling periodico di ricalcolo nel backend.
- `git push --force` su branch condivisi.
