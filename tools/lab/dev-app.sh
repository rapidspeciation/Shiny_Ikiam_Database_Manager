#!/usr/bin/env bash
# A short-lived copy of the lab app for one chat's work (screenshots, UI checks, a quick try), from this checkout:
# LOCAL_MODE on the lab's snapshot, its own folder and port, light settings (one tools worker, one search worker, no photo readings,
# idle workers and identifier stopped soon), no T3. It runs as its own user unit with a time limit (default 90 min) and a
# memory ceiling (default 3 GB: a start peaks near 1.5 GB, an idle copy holds about 0.2 GB), and is stopped as soon as the
# chat that started it ends (tools/lab/reap.mjs, every 5 minutes).
# Memory: tools/lab/INSTANCES.md.
#   tools/lab/dev-app.sh [--port 8821] [--readonly] [--fresh] [--dir <folder>] [--ttl 90m] [--max 3G] [--env K=V …]   start; waits until it answers
# Without --port, the first free port from 8821; --fresh: a new folder (<lab>/dev/<port>-<time>) instead of <lab>/dev/<port>.
# Several can run side by side, as many as memory allows, each on its own copy of the workbook's rows
# (server/file-sheets.mjs) and its own database; none reaches the team's workbook. Agents: tools/lab/INSTANCES.md.
# --env (repeatable) adds or overrides one of the app's settings (the benchmark, tools/perf/app-bench, gives it the
# identifier's folder, its database copy's photos and T3's addresses this way).
# --readonly: no copy of the workbook's rows (some 440 MB): the shared rows file itself, never written; edits stay in the
# copy's memory (LOCAL_SHEETS=readonly, server/file-sheets.mjs), and the next start does not wait until this one settles.
# One beside the snapshot that is out of date is left as it is: the one used is then made in <lab>/rows.
# --port 0: a free port the system gives, read back from <folder>/port, in a folder of its own. With --readonly too, any
# number of starts go side by side, with no turns. Several for one test run, without systemd: tools/lab/multi-instance.mjs.
# KNOWLEDGE_DIR in the caller's environment is passed on (no documents folder without it).
#   tools/lab/dev-app.sh --stop --port 8821
#   tools/lab/dev-app.sh --list          each one's port, folder and memory
# The admin `lab` is made at the first start of a folder (its password in <folder>/credentials.json, 600), but the login
# is open: any password logs in (ITHOMIINI_LAB_OPEN_LOGIN=1; a blank or unknown username is `lab`). LAB_OPEN_LOGIN=0
# keeps the real password check.
# Refuses to start with less than 2.5 GB available (MemAvailable), or with DEV_APP_LIMIT of these running already when
# that is set (no limit by default).
set -euo pipefail
HERE="$(cd "$(dirname "$0")/../.." && pwd)"
LAB="${ITHOMIINI_LAB_DIR:-$HOME/.cache/ithomiini-lab}"
PORT="" DIR="" TTL="${DEV_APP_TTL:-90m}" MAX="${DEV_APP_MAX:-3G}" ACTION=start FRESH=0
LIMIT="${DEV_APP_LIMIT:-}"
OPEN="${LAB_OPEN_LOGIN:-1}"
[[ "$OPEN" =~ ^[01]$ ]] || { echo "LAB_OPEN_LOGIN is 1 (any password logs in, the default) or 0" >&2; exit 2; }
SHEETS_MODE=file
HAS_NODE_OPTIONS=0
EXTRA=()
while [ $# -gt 0 ]; do
  case "$1" in
    --port) PORT="$2"; shift 2 ;;
    --dir) DIR="$2"; shift 2 ;;
    --ttl) TTL="$2"; shift 2 ;;
    --max) MAX="$2"; shift 2 ;;
    --env)
      [[ "$2" =~ ^[A-Z_][A-Z0-9_]*= ]] || { echo "--env K=V, not $2" >&2; exit 2; }
      case "$2" in
        LOCAL_SHEETS=*) SHEETS_MODE="${2#LOCAL_SHEETS=}" ;;
        READ_ONLY_SNAPSHOT=1) SHEETS_MODE=readonly ;;
        NODE_OPTIONS=*) HAS_NODE_OPTIONS=1 ;;
      esac
      EXTRA+=(-E "$2"); shift 2 ;;
    --readonly) SHEETS_MODE=readonly; EXTRA+=(-E LOCAL_SHEETS=readonly); shift ;;
    --fresh) FRESH=1; shift ;;
    --stop) ACTION=stop; shift ;;
    --list) ACTION=list; shift ;;
    *) echo "Unknown option $1 (see the top of $0)" >&2; exit 2 ;;
  esac
done
# The port of a unit started with --port 0 (its port file), or nothing.
auto_port() { cat "$(systemctl --user show -p Environment --value "$1" | tr ' ' '\n' | sed -n 's/^APP_PORT_FILE=//p')" 2>/dev/null || true; }
if [ "$ACTION" = list ]; then
  for unit in $(systemctl --user list-units 'ithomiini-dev-*' --plain --no-legend --state=active | awk '{print $1}'); do
    mem=$(systemctl --user show -p MemoryCurrent --value "$unit")
    [[ "$mem" =~ ^[0-9]+$ ]] && mem="$((mem / 1048576)) MB" || mem="?"
    case "$unit" in ithomiini-dev-auto-*) mem="$mem  port $(auto_port "$unit")" ;; esac
    echo "$unit  memory $mem  $(systemctl --user show -p Description --value "$unit")"
  done
  exit 0
fi
if [ "$ACTION" = start ]; then
  [ "$FRESH" = 1 ] && [ -n "$DIR" ] && { echo "--fresh makes its own folder: give --fresh or --dir, not both" >&2; exit 2; }
  # Read only on a port of the system's choice: nothing for two starts to share, so no turns.
  TURNS=1
  [ "$SHEETS_MODE" = readonly ] && [ "$PORT" = 0 ] && TURNS=0
  # One start at a time, from choosing the port until it has settled (its first sync and warm-up done, see the end):
  # two starts together could take the same port, pass the limit together, or both pass the memory check before
  # either has grown.
  mkdir -p "$LAB"
  exec 9>"$LAB/.start.lock"
  [ "$TURNS" = 0 ] || flock -n 9 || { echo "Waiting for another dev-app start to finish…" >&2; flock -w 1800 9 || { echo "Gave up after 30 min waiting for other starts ($LAB/.start.lock)." >&2; exit 1; }; }
fi
if [ -z "$PORT" ] && [ "$ACTION" = start ]; then
  # The first port from 8821 that no app listens on and no dev app's unit holds.
  for p in $(seq 8821 8899); do
    systemctl --user is-active --quiet "ithomiini-dev-$p.service" && continue
    [ "$(ss -Hltn "sport = :$p" | wc -l)" -eq 0 ] && { PORT=$p; break; }
  done
fi
[[ "$PORT" =~ ^[0-9]+$ ]] || { echo "--port <number> is needed (or no free port in 8821-8899)" >&2; exit 2; }
UNIT="ithomiini-dev-$PORT"
if [ "$ACTION" = stop ]; then
  if ! systemctl --user is-active --quiet "$UNIT.service"; then
    for unit in $(systemctl --user list-units 'ithomiini-dev-auto-*' --plain --no-legend --state=active | awk '{print $1}'); do
      [ "$(auto_port "$unit")" = "$PORT" ] && UNIT="${unit%.service}"
    done
  fi
  systemctl --user stop "$UNIT.service" 2>/dev/null && echo "Stopped $UNIT" || echo "$UNIT was not running"
  exit 0
fi
AUTO=0
if [ "$PORT" = 0 ]; then
  AUTO=1
  own="auto-$(date +%Y%m%dT%H%M%S)-$$"
  UNIT="ithomiini-dev-$own"
  DIR="${DIR:-$LAB/dev/$own}"
fi
systemctl --user is-active --quiet "$UNIT.service" && { echo "$UNIT is running already (http://127.0.0.1:$PORT)"; exit 0; }
running=$(systemctl --user list-units 'ithomiini-dev-*' --plain --no-legend --state=active | wc -l)
[ -z "$LIMIT" ] || [ "$running" -lt "$LIMIT" ] || { echo "$running dev apps run already (DEV_APP_LIMIT=$LIMIT; tools/lab/dev-app.sh --list): stop one first." >&2; exit 1; }
avail=$(awk '/MemAvailable/ {print int($2/1024)}' /proc/meminfo)
[ "$avail" -ge 2560 ] || { echo "Only ${avail} MB of memory available (2.5 GB needed): not started." >&2; exit 1; }
[ -f "$LAB/snapshot.json" ] || { echo "No $LAB/snapshot.json: run tools/lab/snapshot.sh first" >&2; exit 1; }
[ "$FRESH" = 1 ] && [ -z "$DIR" ] && DIR="$LAB/dev/$PORT-$(date +%Y%m%dT%H%M%S)"
DIR="${DIR:-$LAB/dev/$PORT}"
mkdir -p "$DIR"
chmod 700 "$DIR"
[ -s "$DIR/setup-token" ] || (umask 077; head -c 24 /dev/urandom | base64 | tr -d '/+=' > "$DIR/setup-token")
# The chat that asked for it: the nearest `claude` (or `codex`) above this shell; the reaper stops the app when it is gone.
owner=0
pid=$$
while [ "$pid" -gt 1 ]; do
  comm="$(cat "/proc/$pid/comm" 2>/dev/null || true)"
  if [ "$comm" = claude ] || [ "$comm" = codex ]; then owner=$pid; break; fi
  pid="$(awk '/^PPid:/ {print $2}' "/proc/$pid/status" 2>/dev/null || echo 1)"
done
# The page, built once when this checkout has none: starts side by side wait for the one building it, also when its
# index.html is there already (the build writes it before it is done). The lock is let go at once when there is one.
exec 8>"$LAB/.build-$(printf %s "$HERE" | sha256sum | cut -c1-16).lock"
flock -n 8 || { echo "Waiting for another start to build web/…" >&2; flock -w 1800 8 || { echo "Gave up after 30 min waiting for the build of web/." >&2; exit 1; }; }
[ -f "$HERE/web/index.html" ] || npm --prefix "$HERE" run build 8>&-
exec 8>&-
# The documents folder (sync_documents, search of the team's documents) only when the caller sets KNOWLEDGE_DIR, as
# tools/assistant-eval/eval-app.mjs passes its environment on; by default none, and the tool says so. --env still wins.
[ -z "${KNOWLEDGE_DIR:-}" ] || EXTRA=(-E "KNOWLEDGE_DIR=$KNOWLEDGE_DIR" "${EXTRA[@]}")
# The workbook's rows file (server/file-sheets.mjs), one per snapshot and version of the code that shapes the rows,
# made here (under the start lock) so the app only copies it. With rows in SQLite, a 1280 MB V8 heap cap trims the
# start peak; in-memory mode (LOCAL_SHEETS=memory, or if the file could not be made here) keeps 2048 MB so parsing
# and holding the snapshot does not hit the heap limit.
HEAP=1280
ROWS_DIR=()
[ "$SHEETS_MODE" != readonly ] || ROWS_DIR=("$LAB/rows")
if [ "$SHEETS_MODE" = memory ]; then
  HEAP=2048
elif ! systemd-run --user --scope -q -p MemoryMax=3G node "$HERE/server/file-sheets.mjs" ensure "$LAB/snapshot.json" "${ROWS_DIR[@]}"; then
  HEAP=2048
  echo "The rows file could not be made here: the app tries again itself, else keeps the workbook in memory (about 0.7 GB more)." >&2
fi
# The app's own address, for its links (with --port 0 it is not known before the start: none).
url_of() { URL="http://127.0.0.1:$PORT"; }
PORT_ENV=(-E APP_PORT_FILE="$DIR/port")
[ "$AUTO" = 1 ] || { url_of; PORT_ENV+=(-E APP_PUBLIC_URL="$URL" -E ITHOMIINI_LAB_URL="$URL"); }
# Ready once it answers and its first sync of the snapshot is done (the sync starts before it listens, so an answer
# that is not "syncing" comes after it). If a default 1280 MB start falls back to in-memory rows and stops while
# starting (V8 heap limit), retry once at 2048 MB without overriding an explicit --env NODE_OPTIONS=...
state=""
# Until this start is done, any way out of it (a failure, no answer in time, Ctrl-C, a kill) stops the unit it started:
# known by START, so never another start's unit of that name.
START="$$-$(head -c 8 /dev/urandom | od -An -tx1 | tr -d ' \n')"
give_up() {
  local rc=$?
  trap - EXIT INT TERM HUP
  if systemctl --user show -p Environment --value "$UNIT.service" 2>/dev/null | tr ' ' '\n' | grep -qxF "DEV_APP_START=$START"; then
    systemctl --user stop "$UNIT.service" 2>/dev/null && echo "Stopped $UNIT" >&2 || true
  fi
  exit "$rc"
}
trap give_up EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
trap 'exit 129' HUP
for attempt in 1 2; do
  log_offset=0
  [ -f "$DIR/app.log" ] && log_offset=$(wc -c < "$DIR/app.log")
  rm -f -- "$DIR/port"
  [ "$AUTO" = 0 ] || { PORT=0; URL=""; }
  systemd-run --user --unit="$UNIT" --collect --quiet \
    --description="Ithomiini dev app :$PORT ($DIR), for pid $owner, $TTL at most" \
    -p WorkingDirectory="$HERE" -p RuntimeMaxSec="$TTL" -p MemoryMax="$MAX" -p MemorySwapMax=1G \
    -p StandardOutput=append:"$DIR/app.log" -p StandardError=append:"$DIR/app.log" \
    -E DEV_APP_OWNER="$owner" -E DEV_APP_START="$START" -E LOCAL_ROWS_DIR="$LAB/rows" \
    -E LOCAL_MODE=1 -E SEED_FILE="$LAB/snapshot.json" -E DATABASE_PATH="$DIR/app.sqlite" -E PHOTO_CACHE_DIR="$DIR/photos" \
    -E DRIVE_LISTING_FILE="$LAB/drive-listing.json" -E DRIVE_ACCOUNT=jmithominii@gmail.com \
    -E APP_HOST=127.0.0.1 -E APP_PORT="$PORT" -E APP_BASE_PATH=/ "${PORT_ENV[@]}" \
    -E SECURE_COOKIES=0 -E SYNC_INTERVAL_MS=0 -E ITHOMIINI_LAB_OPEN_LOGIN="$OPEN" \
    -E SETUP_TOKEN="$(cat "$DIR/setup-token")" -E ITHOMIINI_GOG_BIN="$HERE/tools/lab/fake-gog.sh" -E GOG_ACCOUNT=lab \
    -E READINGS=0 -E ASSISTANT_TOOL_WORKERS=1 -E SEARCH_WORKERS=1 -E WORKER_IDLE_MINUTES=5 -E IDENTIFIER_IDLE_MINUTES=2 \
    -E NODE_OPTIONS="--max-old-space-size=$HEAP --expose-gc" -E PATH="$PATH" -E HOME="$HOME" \
    "${EXTRA[@]}" \
    node server/index.mjs
  state=""
  stopped=0
  deadline=$((SECONDS + 300))
  while [ "$SECONDS" -lt "$deadline" ]; do
    if [ -z "$URL" ] && [ -s "$DIR/port" ]; then PORT="$(cat "$DIR/port")"; url_of; fi
    health="$([ -z "$URL" ] || curl -fs -m 5 "$URL/health" || true)"
    if [ -n "$health" ] && ! grep -q '"sync":"syncing"' <<<"$health"; then
      state="$(grep -o '"sync":"[^"]*"' <<<"$health" | head -n 1 | cut -d'"' -f4)"
      break
    fi
    if ! systemctl --user is-active --quiet "$UNIT.service"; then
      stopped=1
      break
    fi
    sleep 0.5
  done
  if [ "$stopped" = 1 ]; then
    if [ "$attempt" = 1 ] && [ "$HEAP" = 1280 ] && [ "$HAS_NODE_OPTIONS" = 0 ] && [ -f "$DIR/app.log" ] \
      && tail -c +"$((log_offset + 1))" "$DIR/app.log" | grep -F "Workbook rows kept in memory" >/dev/null; then
      echo "$UNIT stopped after falling back to in-memory rows (likely the 1280 MB heap cap): retrying once at 2048 MB." >&2
      systemctl --user reset-failed "$UNIT.service" 2>/dev/null || true
      HEAP=2048
      continue
    fi
    echo "$UNIT stopped while starting: $DIR/app.log" >&2
    tail -n 20 "$DIR/app.log" >&2
    exit 1
  fi
  break
done
[ -n "$state" ] || { echo "$UNIT did not finish its first sync within 5 min: $DIR/app.log" >&2; exit 1; }
[ "$state" != error ] || { echo "$UNIT: its first sync failed: $DIR/app.log" >&2; tail -n 20 "$DIR/app.log" >&2; exit 1; }
if [ ! -s "$DIR/credentials.json" ]; then
  PASS="$(head -c 12 /dev/urandom | base64 | tr -d '/+=' | head -c 14)"
  node -e '
    const [url, token, pass, file] = process.argv.slice(1);
    fetch(url + "/api/auth/setup", { method: "POST", headers: { "content-type": "application/json", origin: url },
      body: JSON.stringify({ token, username: "lab", password: pass, displayName: "Lab" }) })
      .then(async r => { if (!r.ok) throw new Error("setup: " + r.status + " " + (await r.text()).slice(0, 200));
        require("fs").writeFileSync(file, JSON.stringify({ url, username: "lab", password: pass }, null, 1), { mode: 0o600 }); })
      .catch(e => { console.error(e.message); process.exit(1); });
  ' "$URL" "$(cat "$DIR/setup-token")" "$PASS" "$DIR/credentials.json"
fi
trap - EXIT INT TERM HUP
# The next start waits until this copy has settled too (/health "settled": its checks' warm-up done, its start's
# memory given back, some 10-30 s after the first sync), so no two copies' starts overlap: each one's heavy part
# has the PC to itself and is small again within about a minute. A holder in the background keeps the lock until
# then (3 min at most), and this script answers now. Read only: no turn to wait for.
[ "$SHEETS_MODE" = readonly ] || setsid bash -c '
  until=$((SECONDS + 180))
  while [ "$SECONDS" -lt "$until" ] && systemctl --user is-active --quiet "$1.service"; do
    curl -fs -m 5 "$2/health" | grep -q "\"settled\":true" && break
    sleep 2
  done' dev-app-settle "$UNIT" "$URL" </dev/null >/dev/null 2>&1 &
exec 9>&-
[ "$OPEN" = 1 ] && login="user lab, any password works" || login="$DIR/credentials.json"
echo "Dev app on $URL (unit $UNIT, stops by itself after $TTL or when pid $owner ends; first sync: $state; log $DIR/app.log; login: $login)"
