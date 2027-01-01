#!/usr/bin/env bash
# Verification gate for rstmanager: the "definition of done" in one command.
#
#   scripts/check.sh           fix lint/format, then compile + test only the modules touched
#                              since the merge-base with master (working tree included)
#   scripts/check.sh --ci      exactly what CI runs: no fixes, check-only, every module
#   scripts/check.sh --quick   house-rule guard + compile (Test scope) of touched modules, no tests
#
# Module impact: domain → domain + service (service depends on it); service → service;
# frontend → frontend; build files / project/ → everything.
set -euo pipefail

cd "$(git rev-parse --show-toplevel)"
mode="${1:-fix}"
sbt_cmd=(sbt -batch -no-colors)

# sbt 2 reads its arguments as one command line: join the tasks with `;`.
run_sbt() {
  local IFS=';'
  exec "${sbt_cmd[@]}" "$*"
}

guard() {
  echo "▶ scala_guard (regole del repo)"
  python3 .claude/hooks/scala_guard.py --all
}

if [[ "$mode" == "--ci" ]]; then
  guard
  run_sbt scalafmtCheckAll scalafmtSbtCheck "scalafixAll --check" test
fi

base="$(git merge-base HEAD origin/master 2>/dev/null || git merge-base HEAD master)"
changed="$( { git diff --name-only "$base"; git ls-files --others --exclude-standard; } | sort -u)"

declare -A mods=()
while IFS= read -r f; do
  case "$f" in
    domain/*) mods[domain]=1; mods[service]=1 ;;
    service/*) mods[service]=1 ;;
    frontend/*) mods[frontend]=1 ;;
    shared/*) mods[sharedJVM]=1; mods[sharedJS]=1; mods[service]=1; mods[frontend]=1 ;;
    build.sbt | project/*) mods[sharedJVM]=1; mods[sharedJS]=1; mods[domain]=1; mods[service]=1; mods[frontend]=1 ;;
  esac
done <<< "$changed"

if [[ ${#mods[@]} -eq 0 ]]; then
  echo "Nessun modulo Scala toccato rispetto a ${base:0:8}: niente da verificare."
  exit 0
fi

ordered=()
for m in sharedJVM sharedJS domain service frontend; do [[ -n "${mods[$m]:-}" ]] && ordered+=("$m"); done
echo "Moduli da verificare: ${ordered[*]}"

guard

tasks=()
case "$mode" in
  --quick)
    for m in "${ordered[@]}"; do tasks+=("$m/Test/compile"); done ;;
  fix | --fix)
    tasks+=(scalafixAll scalafmtAll scalafmtSbt)
    for m in "${ordered[@]}"; do tasks+=("$m/test"); done ;;
  *)
    echo "Uso: $0 [--fix|--quick|--ci]" >&2; exit 64 ;;
esac

run_sbt "${tasks[@]}"
