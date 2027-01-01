#!/usr/bin/env python3
"""Fast house-rule guard for rstmanager Scala sources.

Catches, in milliseconds, the violations that otherwise only surface after a slow
`sbt compile` / `scalafix --check` round trip, plus architectural rules no linter
enforces (no clock/RNG/effects in `domain`, the `gitbub` frontend package, ...).

Usage:
  - as a Claude Code PostToolUse hook: reads the hook JSON on stdin, checks the
    edited file, exits 2 with the findings on stderr (fed back to the agent);
  - from the shell: `scala_guard.py FILE...` or `scala_guard.py --all` (exit 1 on findings).

Comments and string literals are blanked before matching, so prose and Italian
UI copy never trigger a rule.
"""

from __future__ import annotations

import json
import os
import re
import subprocess
import sys
from dataclasses import dataclass
from pathlib import Path

ROOT = Path(os.environ.get("CLAUDE_PROJECT_DIR") or Path(__file__).resolve().parents[2])


@dataclass(frozen=True)
class Rule:
    pattern: re.Pattern[str]
    message: str
    applies: "callable[[str], bool]"  # type: ignore[valid-type]


def _everywhere(_: str) -> bool:
    return True


def _domain_main(path: str) -> bool:
    return path.startswith("domain/src/main/")


def _service_main(path: str) -> bool:
    return path.startswith("service/src/main/")


def _shared(path: str) -> bool:
    return path.startswith("shared/src/")


def _frontend(path: str) -> bool:
    return path.startswith("frontend/src/")


def _frontend_main_not_client(path: str) -> bool:
    return path.startswith("frontend/src/main/") and not path.endswith("/api/ApiClient.scala")


def _main_not_entrypoint(path: str) -> bool:
    return "/src/main/" in path and not path.endswith("/Main.scala")


def _not_planning_clock(path: str) -> bool:
    return _service_main(path) and not path.endswith("/PlanningClock.scala")


R = re.compile
RULES: list[Rule] = [
    # --- scalafix DisableSyntax / compiler flags (all modules) ---
    Rule(R(r"(?<![\w.])null(?![\w])"), "literal `null` vietato (explicit-nulls: usa Option / `.nn` al confine Java/JS)", _everywhere),
    Rule(R(r"\.asInstanceOf\b"), "`asInstanceOf` vietato: restringi con pattern matching (o facade `@js.native trait` nel frontend)", _everywhere),
    Rule(R(r"\.isInstanceOf\b"), "`isInstanceOf` vietato: usa pattern matching", _everywhere),
    Rule(R(r"(?<![\w.])throw\s"), "`throw` vietato (scalafix noThrows): errori come valori (Either / ValidatedNec / IO.raiseError al confine)", _everywhere),
    Rule(R(r"(?<![\w.`])return(?![\w`])"), "`return` vietato: espressioni, non salti", _everywhere),
    Rule(R(r"\bfinal\s+val\b"), "`final val` vietato da scalafix: usa `val`", _everywhere),
    # --- domain purity ---
    Rule(R(r"\b(Instant|ZonedDateTime|LocalDate|LocalDateTime|LocalTime|OffsetDateTime)\.now\b"), "il dominio non legge l'orologio: ricevi `now`/`today` dal servizio (context.command.time)", _domain_main),
    Rule(R(r"\brandomUUID\b|\bscala\.util\.Random\b|\bnew\s+Random\b"), "il dominio non usa RNG: gli id arrivano dal servizio", _domain_main),
    Rule(R(r"\bSystem\.(currentTimeMillis|nanoTime)\b|\bClock\.system"), "il dominio non legge l'orologio di sistema", _domain_main),
    Rule(R(r"^\s*import\s+(cats\.effect|fs2|skunk|org\.http4s|sttp|edomata\.backend)\b", re.M), "il dominio è puro: niente effetti / I/O / backend (spostalo in `service`)", _domain_main),
    Rule(R(r"^\s*import\s+io\.github\.nicolasfara\.rstmanager\.[\w.]*service\b", re.M), "`domain` non dipende mai da `service`", _domain_main),
    Rule(R(r"\bunsafeRun\w*"), "`unsafeRun*` solo in `Main` / test", _main_not_entrypoint),
    # --- service ---
    Rule(R(r"\b(ZonedDateTime|LocalDate|LocalDateTime)\.now\b"), "ora aziendale solo da `PlanningClock` (fuso Europe/Rome) o `IO.realTimeInstant`, mai `now()` nel fuso del server", _not_planning_clock),
    Rule(R(r"\bscala\.concurrent\.Future\b|\bAwait\.result\b"), "niente Future/Await nel backend: cats-effect IO", _service_main),
    # --- shared ---
    Rule(
        R(r"^\s*import\s+(io\.github\.nicolasfara\.rstmanager\.(customer|hr|work|planning|warehouse|service|time)\b|cats\.|io\.github\.iltotore|sttp\.|edomata)", re.M),
        "il modulo `shared` contiene solo DTO e codec circe: niente dominio, cats, iron o tapir (le conversioni stanno nel service)",
        _shared,
    ),
    # --- frontend ---
    Rule(R(r"^\s*package\s+io\.github\.", re.M), "il package del frontend è `io.gitbub.nicolasfara.rstmanager` (grafia intenzionale)", _frontend),
    Rule(R(r"\bdom\.fetch\b"), "nessun `fetch` diretto nelle pagine: aggiungi un metodo in `api/ApiClient`", _frontend_main_not_client),
]

_TRIPLE = R(r'"""(?:.|\n)*?"""')
_STRING = R(r'"(?:\\.|[^"\\\n])*"')
_CHAR = R(r"'(?:\\.|[^'\\\n])'")
_BLOCK = R(r"/\*(?:.|\n)*?\*/")
_LINE = R(r"//[^\n]*")


def _blank(match: re.Match[str]) -> str:
    # Keep newlines so line numbers stay right.
    return "".join("\n" if c == "\n" else " " for c in match.group(0))


def strip_comments_and_strings(source: str) -> str:
    for pattern in (_TRIPLE, _STRING, _CHAR, _BLOCK, _LINE):
        source = pattern.sub(_blank, source)
    return source


def check(path: Path) -> list[str]:
    try:
        rel = path.resolve().relative_to(ROOT).as_posix()
    except ValueError:
        return []
    if not rel.endswith(".scala") or "/target/" in rel or rel.startswith(("project/", ".")):
        return []
    try:
        code = strip_comments_and_strings(path.read_text(encoding="utf-8"))
    except OSError:
        return []
    findings: list[str] = []
    lines = code.splitlines()
    for rule in RULES:
        if not rule.applies(rel):
            continue
        for match in rule.pattern.finditer(code):
            line_no = code.count("\n", 0, match.start()) + 1
            snippet = lines[line_no - 1].strip() if line_no <= len(lines) else ""
            findings.append(f"{rel}:{line_no}: {rule.message}\n    {snippet[:140]}")
    return findings


def all_sources() -> list[Path]:
    out = subprocess.run(["git", "ls-files", "*.scala"], cwd=ROOT, capture_output=True, text=True, check=True).stdout
    return [ROOT / line for line in out.splitlines() if line]


def main(argv: list[str]) -> int:
    if len(argv) > 1:
        paths = all_sources() if argv[1] == "--all" else [Path(a) for a in argv[1:]]
        findings = [f for p in paths for f in check(p)]
        print("\n".join(findings) if findings else "scala_guard: nessuna violazione.")
        return 1 if findings else 0

    # Hook mode.
    try:
        payload = json.load(sys.stdin)
    except json.JSONDecodeError:
        return 0
    file_path = (payload.get("tool_input") or {}).get("file_path")
    if not file_path:
        return 0
    findings = check(Path(file_path))
    if findings:
        print("Regole del repo violate (vedi .claude/rules/):\n" + "\n".join(findings), file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
