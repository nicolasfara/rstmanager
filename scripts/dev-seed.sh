#!/usr/bin/env bash
# Seeds a local rstmanager stack with sample data (customers, employees, task and
# manufacturing catalogs, orders with progress) and computes a planning attempt.
# DEVELOPMENT ONLY: it logs in with the demo `admin` user of keycloak/rstmanager-realm.dev.json
# through the password grant, which only the dev realm enables.
#
# Idempotent: it exits without changes when the API already holds orders.
# Requires bash, curl, jq and GNU date. Dates are relative to today (Europe/Rome).
#
# Environment (defaults target a stack published on the host):
#   SEED_API_URL    backend API base   (http://localhost:8080/api/v1)
#   SEED_TOKEN_URL  Keycloak token URL (http://localhost:8081/auth/realms/rstmanager/protocol/openid-connect/token)
#   SEED_CLIENT_ID  OIDC client        (rstmanager-frontend)
#   SEED_USERNAME / SEED_PASSWORD      (admin / admin123!)
set -euo pipefail

API_URL="${SEED_API_URL:-http://localhost:8080/api/v1}"
TOKEN_URL="${SEED_TOKEN_URL:-http://localhost:8081/auth/realms/rstmanager/protocol/openid-connect/token}"
CLIENT_ID="${SEED_CLIENT_ID:-rstmanager-frontend}"
USERNAME="${SEED_USERNAME:-admin}"
PASSWORD="${SEED_PASSWORD:-admin123!}"
export TZ=Europe/Rome

for tool in curl jq date; do
  command -v "$tool" >/dev/null || { echo "dev-seed: '$tool' is required" >&2; exit 1; }
done
date -d '+1 day' >/dev/null 2>&1 || { echo "dev-seed: GNU date (date -d) is required" >&2; exit 1; }

log() { printf '%s\n' "$*" >&2; }

uuid() {
  if [[ -r /proc/sys/kernel/random/uuid ]]; then cat /proc/sys/kernel/random/uuid
  else uuidgen | tr '[:upper:]' '[:lower:]'
  fi
}

# ISO-8601 date-time `$1` days from today (negative = past) at `$2` (HH:MM, default 17:00), company time zone.
day() { date -d "$(date +%F) ${1} days ${2:-17:00}" +%Y-%m-%dT%H:%M:00.000%:z; }

# --- waiting & auth -----------------------------------------------------------

wait_for() {
  local name="$1" url="$2" i
  for i in $(seq 1 60); do
    if curl -fsS -o /dev/null "$url" 2>/dev/null; then return 0; fi
    ((i == 1)) && log "Waiting for $name at $url ..."
    sleep 3
  done
  log "dev-seed: $name is not reachable at $url"; exit 1
}

wait_for "backend" "${API_URL%/}/health"
wait_for "Keycloak" "${TOKEN_URL%/protocol/openid-connect/token}"

TOKEN=""
login() {
  local response
  response="$(curl -sS -X POST "$TOKEN_URL" \
    --data-urlencode grant_type=password \
    --data-urlencode "client_id=$CLIENT_ID" \
    --data-urlencode "username=$USERNAME" \
    --data-urlencode "password=$PASSWORD" \
    --data-urlencode scope=openid)"
  TOKEN="$(jq -r '.access_token // empty' <<<"$response")"
  if [[ -z "$TOKEN" ]]; then
    log "dev-seed: login as '$USERNAME' failed: $response"
    log "Is the dev realm (keycloak/rstmanager-realm.dev.json) imported? See README 'Local environment with sample data'."
    exit 1
  fi
}
login

# api METHOD PATH [JSON-BODY] -> prints the response body; aborts on HTTP >= 400.
api() {
  local method="$1" path="$2" body="${3:-}" out status
  out="$(mktemp)"
  local args=(-sS -o "$out" -w '%{http_code}' -X "$method" -H "Authorization: Bearer $TOKEN" -H 'Accept: application/json')
  [[ -n "$body" ]] && args+=(-H 'Content-Type: application/json' --data-binary "$body")
  status="$(curl "${args[@]}" "${API_URL%/}$path")"
  if ((status >= 400)); then
    log "dev-seed: $method $path -> HTTP $status"
    log "$(cat "$out")"
    [[ -n "$body" ]] && log "request: $body"
    rm -f "$out"; exit 1
  fi
  cat "$out"; rm -f "$out"
}

# --- idempotency --------------------------------------------------------------

existing_orders="$(api GET '/orders?limit=1' | jq '.total')"
if ((existing_orders > 0)); then
  log "dev-seed: $existing_orders orders already exist, nothing to do (reset with 'down -v' to reseed)."
  exit 0
fi

# --- customers ----------------------------------------------------------------

customer() { # name surname type businessName city boatModel boatName port
  jq -n --arg name "$1" --arg surname "$2" --arg type "$3" --arg business "$4" --arg city "$5" \
    --arg model "$6" --arg boat "$7" --arg port "$8" '{
      name: $name, surname: $surname,
      email: (($name + "." + $surname | ascii_downcase) + "@example.com"),
      phone: "+39333000000", street: "Via del Porto 1", city: $city, postalCode: "47921", country: "IT",
      fiscalCode: null, customerType: $type, businessName: (if $business == "" then null else $business end),
      pec: null, notes: "Cliente di esempio (dev-seed)",
      boatModel: $model, boatName: $boat, boatBerth: "A1", port: $port
    }' | api POST /customers "$(cat)" | jq -r .id
}

log "Creating customers..."
CUST_1="$(customer Giulia Bianchi individual "" Rimini "Sun Odyssey 410" Aurora "Marina di Rimini")"
CUST_2="$(customer Paolo Conti company "Nautica Conti S.r.l." Cesenatico "Beneteau Oceanis 46" Libeccio "Porto di Cesenatico")"
CUST_3="$(customer Elena Marino individual "" Ravenna "Bavaria C42" Gabbiano "Marinara di Ravenna")"
CUSTOMERS=("$CUST_1" "$CUST_2" "$CUST_3")

# --- employees ----------------------------------------------------------------

employee() { # name surname kind weeklyHours(for part_time, else "")
  jq -n --arg name "$1" --arg surname "$2" --arg kind "$3" --arg hours "$4" '{
      name: $name, surname: $surname,
      contract: {kind: $kind, startDate: "2024-01-01T00:00:00.000Z", endDate: null,
                 weeklyHours: (if $hours == "" then null else ($hours | tonumber) end)},
      budgetWeeklyHours: (if $hours == "" then 40 else ($hours | tonumber) end),
      overrides: []
    }' | api POST /employees "$(cat)" | jq -r .id
}

log "Creating employees..."
EMP_1="$(employee Marco Rossi full_time "")"
EMP_2="$(employee Luca Ferri full_time "")"
EMP_3="$(employee Sara Verdi full_time "")"
EMP_4="$(employee Anna Neri part_time 20)"

# --- task catalog -------------------------------------------------------------

declare -A TASK
catalog_task() { # name minutes description
  TASK[$1]="$(jq -n --arg name "$1" --argjson minutes "$2" --arg description "$3" \
    '{name: $name, description: $description, requiredMinutes: $minutes, defaultEmployeeId: null}' |
    api POST /tasks "$(cat)" | jq -r .id)"
}

log "Creating task catalog..."
catalog_task Taglio 240 "Taglio del tessuto a misura"
catalog_task Cucitura 480 "Cucitura dei teli e dei rinforzi"
catalog_task Saldatura 360 "Saldatura dei profili e delle cerniere"
catalog_task Montaggio 300 "Montaggio di telaio e accessori"
catalog_task Rifinitura 240 "Rifinitura di bordi e cuciture"
catalog_task Controllo 120 "Controllo qualita' finale"

# --- manufacturing templates (diamond dependencies) ---------------------------

# Diamond A: Taglio -> {Cucitura, Saldatura} -> Montaggio
# Diamond B: Taglio -> {Cucitura, Rifinitura} -> Controllo
template() { # code name description first left right last defaultEmployee(for `right`)
  jq -n --arg code "$1" --arg name "$2" --arg description "$3" \
    --arg a "${TASK[$4]}" --arg b "${TASK[$5]}" --arg c "${TASK[$6]}" --arg d "${TASK[$7]}" --arg emp "$8" '{
      code: $code, name: $name, description: $description,
      taskIds: [$a, $b, $c, $d],
      dependencies: [{taskId: $b, dependsOn: [$a]}, {taskId: $c, dependsOn: [$a]}, {taskId: $d, dependsOn: [$b, $c]}],
      defaultEmployees: [{taskId: $c, employeeId: $emp}],
      taskDurations: null, materials: null
    }' | api POST /manufacturings "$(cat)" | jq -r .id
}

log "Creating manufacturing templates..."
template TPL-CAPOTTINA "Capottina" "Capottina con telaio in acciaio" Taglio Cucitura Saldatura Montaggio "$EMP_2" >/dev/null
template TPL-TENDALINO "Tendalino" "Tendalino parasole con rinforzi" Taglio Cucitura Rifinitura Controllo "$EMP_3" >/dev/null

# --- orders -------------------------------------------------------------------

# Scheduled task ids, keyed "<manufacturing code>:<task name>", for the progress updates below.
declare -A STASK
# The manufacturing being built by mfg(), as JSON.
MFG=""

# mfg CODE COMPLETION_DAYS SCALE DESCRIPTION TASK... -- EDGE...
# Tasks are catalog names (expected minutes = catalog minutes x SCALE); an edge "B<A" means B depends on A.
mfg() {
  local code="$1" completion; completion="$(day "$2")"; local scale="$3" description="$4"; shift 4
  local tasks='[]' deps='[]' name id
  while (($#)) && [[ "$1" != "--" ]]; do
    name="$1"; id="$(uuid)"; STASK["$code:$name"]="$id"
    tasks="$(jq --arg id "$id" --arg task "${TASK[$name]}" --argjson minutes "$(catalog_minutes "$name" "$scale")" \
      '. + [{id: $id, taskId: $task, status: "pending", expectedMinutes: $minutes, completedMinutes: 0, completionDate: null}]' <<<"$tasks")"
    shift
  done
  (($#)) && shift
  local edge target source
  for edge in "$@"; do
    target="${edge%%<*}"; source="${edge#*<}"
    deps="$(jq --arg t "${TASK[$target]}" --arg s "${TASK[$source]}" '
      if any(.[]; .taskId == $t) then map(if .taskId == $t then .dependsOn += [$s] else . end)
      else . + [{taskId: $t, dependsOn: [$s]}] end' <<<"$deps")"
  done
  MFG="$(jq -n --arg code "$code" --arg completion "$completion" --arg description "$description" \
    --argjson tasks "$tasks" --argjson deps "$deps" '{
      code: $code, completionDate: $completion, status: "not_started", tasks: $tasks, dependencies: $deps,
      startedAt: null, completedAt: null, pausedAt: null, pauseReason: null,
      description: $description, quantity: 1
    }')"
}

declare -A CATALOG_MINUTES=([Taglio]=240 [Cucitura]=480 [Saldatura]=360 [Montaggio]=300 [Rifinitura]=240 [Controllo]=120)
catalog_minutes() { awk -v m="${CATALOG_MINUTES[$1]}" -v s="$2" 'BEGIN { printf "%d", m * s }'; }

diamond_a() { mfg "$1" "$2" "$3" "$4" Taglio Cucitura Saldatura Montaggio -- "Cucitura<Taglio" "Saldatura<Taglio" "Montaggio<Cucitura" "Montaggio<Saldatura"; }
diamond_b() { mfg "$1" "$2" "$3" "$4" Taglio Cucitura Rifinitura Controllo -- "Cucitura<Taglio" "Rifinitura<Taglio" "Controllo<Cucitura" "Controllo<Rifinitura"; }
linear() { mfg "$1" "$2" "$3" "$4" Taglio Cucitura Controllo -- "Cucitura<Taglio" "Controllo<Cucitura"; }

declare -A ORDER_ID          # order label -> id
declare -A MFG_ID            # manufacturing code -> id
declare -A MFG_ORDER         # manufacturing code -> order label

# order LABEL CUSTOMER PRIORITY DELIVERY_DAYS PROMISED_DAYS DESCRIPTION DEPS(index pairs "1<0", or "") MANUFACTURING_JSON...
order() {
  local number="$1" customer="$2" priority="$3" delivery promised; delivery="$(day "$4")"; promised="$(day "$5")"
  local description="$6" deps_spec="$7"; shift 7
  local manufacturings; manufacturings="$(printf '%s\n' "$@" | jq -s .)"
  local deps='null'
  if [[ -n "$deps_spec" ]]; then
    deps="$(tr ' ' '\n' <<<"$deps_spec" | jq -R 'split("<") | {manufacturingIndex: (.[0] | tonumber), dependsOnIndexes: [.[1] | tonumber]}' | jq -s .)"
  fi
  local body response id
  # LABEL only names the order in this script: the server assigns the order number.
  body="$(jq -n --arg customer "$customer" --arg created "$(day -3 09:00)" \
    --arg delivery "$delivery" --arg promised "$promised" --arg priority "$priority" --arg description "$description" \
    --argjson manufacturings "$manufacturings" --argjson deps "$deps" '{
      customerId: $customer, creationDate: $created, deliveryDate: $delivery,
      promisedDeliveryDate: $promised, priority: $priority, manufacturings: $manufacturings,
      description: $description, dependencies: $deps
    }')"
  response="$(api POST /orders "$body")"
  id="$(jq -r .id <<<"$response")"
  ORDER_ID[$number]="$id"
  local code mid
  while IFS=$'\t' read -r code mid; do MFG_ID[$code]="$mid"; MFG_ORDER[$code]="$number"; done \
    < <(jq -r '.manufacturings[] | [.code, .id] | @tsv' <<<"$response")
}

# progress CODE TASK COMPLETED_MINUTES (completed == expected completes the task)
progress() {
  local code="$1" name="$2" minutes="$3"
  api PUT "/orders/${ORDER_ID[${MFG_ORDER[$code]}]}/manufacturings/${MFG_ID[$code]}/tasks/${STASK["$code:$name"]}" \
    "$(jq -n --argjson m "$minutes" '{completedMinutes: $m, expectedMinutes: null}')" >/dev/null
}

log "Creating orders..."
Y="$(date +%Y)"

# Late: urgent, big and due in 3 days.
diamond_a "CAP-$Y-001" 3 2 "Capottina rinforzata"; m1="$MFG"
diamond_b "TEN-$Y-001" 3 1 "Tendalino di poppa"; m2="$MFG"
order "DEMO-$Y-001" "${CUSTOMERS[0]}" urgent 3 3 "Rimessaggio Aurora: capottina e tendalino" "" "$m1" "$m2"

# Late: two chained manufacturings, promised before the delivery date.
diamond_a "CAP-$Y-002" 4 1.5 "Capottina standard"; m1="$MFG"
linear "CUS-$Y-002" 5 1 "Cuscineria pozzetto"; m2="$MFG"
order "DEMO-$Y-002" "${CUSTOMERS[1]}" normal 6 5 "Allestimento Libeccio" "1<0" "$m1" "$m2"

# Only a manufacturing is late: its own deadline is tight, the order's is far away.
diamond_a "CAP-$Y-003" 2 3 "Bimini XL (consegna anticipata in cantiere)"; m1="$MFG"
diamond_b "TEN-$Y-003" 30 1 "Tendalino prua"; m2="$MFG"
order "DEMO-$Y-003" "${CUSTOMERS[2]}" normal 45 40 "Gabbiano: bimini e tendalino" "" "$m1" "$m2"

# Late despite some progress.
diamond_b "TEN-$Y-004" 5 2 "Tendalino grande"; m1="$MFG"
linear "CUS-$Y-004" 6 1.5 "Cuscini dinette"; m2="$MFG"
order "DEMO-$Y-004" "${CUSTOMERS[0]}" urgent 6 6 "Tendalino e cuscini urgenti" "1<0" "$m1" "$m2"

# On time.
diamond_a "CAP-$Y-005" 14 1 "Capottina"; m1="$MFG"
order "DEMO-$Y-005" "${CUSTOMERS[1]}" normal 16 14 "Capottina nuova" "" "$m1"

linear "CUS-$Y-006" 18 1 "Cuscineria prendisole"; m1="$MFG"
diamond_b "TEN-$Y-006" 20 1 "Tendalino"; m2="$MFG"
order "DEMO-$Y-006" "${CUSTOMERS[2]}" normal 21 20 "Prendisole e tendalino" "" "$m1" "$m2"

diamond_a "CAP-$Y-007" 24 1 "Capottina"; m1="$MFG"
diamond_b "TEN-$Y-007" 24 1 "Tendalino"; m2="$MFG"
linear "CUS-$Y-007" 26 1 "Cuscini pozzetto"; m3="$MFG"
order "DEMO-$Y-007" "${CUSTOMERS[0]}" normal 28 26 "Refit completo tessuti" "2<0 2<1" "$m1" "$m2" "$m3"

diamond_b "TEN-$Y-008" 30 1 "Tendalino"; m1="$MFG"
order "DEMO-$Y-008" "${CUSTOMERS[1]}" normal 32 30 "Tendalino di ricambio" "" "$m1"

linear "CUS-$Y-009" 35 1 "Cuscini cabina"; m1="$MFG"
diamond_a "CAP-$Y-009" 35 1 "Sprayhood"; m2="$MFG"
order "DEMO-$Y-009" "${CUSTOMERS[2]}" normal 38 35 "Sprayhood e cuscini" "" "$m1" "$m2"

diamond_a "CAP-$Y-010" 40 1 "Capottina"; m1="$MFG"
order "DEMO-$Y-010" "${CUSTOMERS[0]}" normal 45 42 "Capottina invernale" "" "$m1"

log "Recording task progress..."
progress "CAP-$Y-001" Taglio 480                       # completed
progress "CAP-$Y-001" Cucitura 300                     # in progress
progress "TEN-$Y-001" Taglio 240                       # completed
progress "TEN-$Y-004" Taglio 480                       # completed
progress "TEN-$Y-004" Rifinitura 120                   # in progress
progress "CAP-$Y-005" Taglio 240                       # completed
progress "CAP-$Y-005" Saldatura 180                    # in progress
progress "CUS-$Y-006" Taglio 240                       # completed
progress "CUS-$Y-006" Cucitura 480                     # completed
progress "CUS-$Y-006" Controllo 120                    # completed -> manufacturing completed

# --- planning -----------------------------------------------------------------

log "Computing the planning..."
login # the seed may outlive a short access token
attempt="$(jq -n --arg start "$(date +%Y-%m-%dT00:00:00.000%:z)" --arg now "$(date +%Y-%m-%dT%H:%M:%S.000%:z)" \
  '{id: null, startOn: $start, trigger: {kind: "manual_recovery", orderId: null, manufacturingId: null, taskId: null},
    requestedOn: $now, orderIds: null, employeeIds: null}')"
api POST /planning/attempts "$attempt" >/dev/null

planning=""
for _ in $(seq 1 60); do
  planning="$(api GET /planning/attempts/current)"
  status="$(jq -r .status <<<"$planning")"
  [[ "$status" == "completed" || "$status" == "rejected" ]] && break
  sleep 2
done
if [[ "$status" != "completed" ]]; then
  log "dev-seed: planning did not complete (status: $status)"
  jq -c .errors <<<"$planning" >&2
  exit 1
fi

# --- summary ------------------------------------------------------------------

orders_json="$(api GET '/orders?limit=500' | jq '.items')"
jq -r --argjson planning "$planning" '
  (map({key: .id, value: .number}) | from_entries) as $numbers
  | ([.[].manufacturings[] | {key: .id, value: .code}] | from_entries) as $codes
  | $planning.result as $r
  | "",
    "Seed completed:",
    "  customers 3, employees 4, catalog tasks 6, manufacturing templates 2",
    "  orders \(length), manufacturings \([.[].manufacturings[]] | length), scheduled tasks \([.[].manufacturings[].tasks[]] | length)",
    "  tasks completed \([.[].manufacturings[].tasks[] | select(.status == "completed")] | length), in progress \([.[].manufacturings[].tasks[] | select(.status == "in_progress")] | length)",
    "Planning (version \($planning.version)): \($r.schedules | length) working days scheduled",
    "  delayed orders (\($r.delayedOrders | length)): \([$r.delayedOrders[] | $numbers[.orderId]] | join(", "))",
    "  delayed manufacturings (\($r.delayedManufacturings | length)): \([$r.delayedManufacturings[] | $codes[.manufacturingId]] | join(", "))",
    "  unplanned orders: \($r.unplannedOrders | length)"
' <<<"$orders_json"
