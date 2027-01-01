#!/usr/bin/env python3
"""PreToolUse guard: golden journal fixtures are append-only.

`service/src/test/resources/golden/**` holds the persisted shapes of every event
version ever written (see JournalGoldenSuite). An existing fixture is never edited
or overwritten: a changed shape means a new schema version, an upcaster and *new*
fixtures, while the old ones stay as legacy fixtures. Creating new files is allowed.
"""

from __future__ import annotations

import json
import os
import sys
from pathlib import Path

ROOT = Path(os.environ.get("CLAUDE_PROJECT_DIR") or Path(__file__).resolve().parents[2])
GOLDEN = (ROOT / "service/src/test/resources/golden").resolve()


def main() -> int:
    try:
        payload = json.load(sys.stdin)
    except json.JSONDecodeError:
        return 0
    file_path = (payload.get("tool_input") or {}).get("file_path")
    if not file_path:
        return 0
    path = Path(file_path).resolve()
    if GOLDEN in path.parents and path.exists():
        print(
            f"Bloccato: {path.relative_to(ROOT)} è una fixture golden esistente, e le fixture sono append-only.\n"
            "Se la forma persistita cambia: incrementa currentVersion, aggiungi l'upcaster, crea NUOVE fixture vN+1 e "
            "tieni quelle vecchie come legacy (skill `evolve-event-schema`). Se davvero serve modificarla, chiedilo all'utente.",
            file=sys.stderr,
        )
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main())
