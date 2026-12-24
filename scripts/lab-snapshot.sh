#!/usr/bin/env bash
# The Lab copy's data, made again from the live app's, on claudeclaw:
#   bash /home/ubuntu/ithomiini-lab/current/scripts/lab-snapshot.sh             the database and the workbook
#   bash /home/ubuntu/ithomiini-lab/current/scripts/lab-snapshot.sh --db-only   the database only (seconds; the workbook
#                                                                               stays as the last whole snapshot left it)
#   … --no-restart   leaves Lab stopped: scripts/deploy-lab.sh starts it itself, once, on the new release
#   from a PC: scripts/deploy-lab.sh --snapshot (or --snapshot-db)
# It only reads: the live database through SQLite's online backup on a read-only connection, the team's workbook through
# scripts/cache-sandbox.mjs (a read-only login). What was tried in Lab since the last snapshot is lost: that is the point.
# In the copy nobody is signed in and no login works: sessions, tokens and password hashes are taken out before it is
# put in place (Lab knows its people by the cookie Stable signs, server/lab-channel.mjs).
# Only the Lab service is stopped, while the files change places.
# Tests set ITHOMIINI_APP_ROOT, ITHOMIINI_LAB_ROOT, ITHOMIINI_SERVICE_ENV, ITHOMIINI_NODE and LAB_SCRATCH_BIN (its systemctl).
set -euo pipefail
db_only="" no_restart=""
for arg in "$@"; do
  case "$arg" in
    --db-only) db_only=1 ;;
    --no-restart) no_restart=1 ;;
    *) echo "usage: scripts/lab-snapshot.sh [--db-only] [--no-restart]" >&2; exit 2 ;;
  esac
done
here="$(cd "$(dirname "$0")/.." && pwd -P)"
app="${ITHOMIINI_APP_ROOT:-/home/ubuntu/ithomiini}"
lab="${ITHOMIINI_LAB_ROOT:-/home/ubuntu/ithomiini-lab}"
service="${LAB_SERVICE:-ithomiini-lab.service}"
service_env="${ITHOMIINI_SERVICE_ENV:-$HOME/.config/ithomiini/service.env}"
[ -n "${LAB_SCRATCH_BIN:-}" ] && export PATH="$LAB_SCRATCH_BIN:$PATH"
case "$service" in *lab*) ;; *) echo "Refused: $service is not the Lab service." >&2; exit 1 ;; esac
umask 077
[ -d "$app" ] || { echo "No live app at $app: run this on claudeclaw." >&2; exit 1; }
app="$(cd "$app" && pwd -P)"
# Whatever the settings or the links say, nothing is ever written under the live app.
for dir in "$lab" "$lab/shared"; do
  case "$(realpath -m "$dir")/" in "$app/"*) echo "Refused: $dir is inside the live app ($app)." >&2; exit 1 ;; esac
done
mkdir -p "$lab/shared/home"
shared="$(cd "$lab/shared" && pwd -P)"
setting() { sed -n "s/^$1=//p" "$service_env" 2>/dev/null | tail -n 1 | tr -d "\"'"; }
source_db="$(setting DATABASE_PATH)"
source_db="${source_db:-$app/shared/database.sqlite}"
[ -f "$source_db" ] || { echo "No live database $source_db" >&2; exit 1; }
[ ! "$source_db" -ef "$shared/database.sqlite" ] || { echo "Refused: the Lab database is the live one." >&2; exit 1; }
node="${ITHOMIINI_NODE:-$(sed -n 's/^ExecStart=\([^ ]*\/node\) .*/\1/p' "$here/deploy/ithomiini.service")}"
[ -x "$node" ] || { echo "No node at $node" >&2; exit 1; }
[ -z "$db_only" ] || [ -s "$shared/snapshot.json" ] || { echo "No $shared/snapshot.json yet: the first snapshot is a whole one (without --db-only)." >&2; exit 1; }

exec 9>"$shared/.snapshot.lock"
flock -n 9 || { echo "Another Lab snapshot is being made." >&2; exit 1; }
work="$(mktemp -d "$shared/.snapshot.XXXXXX")"
trap 'rm -rf -- "${work:?}"' EXIT
taken="$(date -u +%FT%TZ)"

nice -n 15 "$node" --input-type=module - "$source_db" "$work/database.sqlite" 9>&- <<'JS'
import { DatabaseSync, backup } from 'node:sqlite';
const [source, copy] = process.argv.slice(2);
const live = new DatabaseSync(source, { readOnly: true });
try {
  await backup(live, copy);
} finally {
  live.close();
}
const db = new DatabaseSync(copy);
// secure_delete: what is deleted leaves the file, not only the tables.
db.exec('PRAGMA journal_mode=DELETE; PRAGMA secure_delete=ON; PRAGMA foreign_keys=OFF;');
const has = table => db.prepare("SELECT 1 FROM sqlite_master WHERE type='table' AND name=?").get(table);
for (const table of ['sessions', 'ai_tokens', 'password_resets']) if (has(table)) db.exec(`DELETE FROM ${table}`);
db.exec("UPDATE users SET salt='', password_hash=''");
const left = db.prepare('SELECT count(*) n FROM sessions').get().n;
const check = Object.values(db.prepare('PRAGMA quick_check').get())[0];
const people = db.prepare('SELECT count(*) n FROM users').get().n;
db.close();
if (left !== 0 || check !== 'ok') throw new Error(`The copy is not usable: ${left} sessions left, check ${check}`);
console.log(`Database copied and checked: ${people} accounts, no sessions, tokens or passwords`);
JS

if [ -z "$db_only" ]; then
  credentials="${GOOGLE_CREDENTIALS_FILE:-$(setting GOOGLE_CREDENTIALS_FILE)}"
  workbook="${WORKBOOK_ID:-$(setting WORKBOOK_ID)}"
  (
    cd "$here"
    export GOOGLE_CREDENTIALS_FILE="$credentials"
    if [ -n "$workbook" ]; then export WORKBOOK_ID="$workbook"; fi
    nice -n 15 "$node" scripts/cache-sandbox.mjs "$work/snapshot.json" 9>&-
  )
  "$node" -e 'const s = JSON.parse(require("fs").readFileSync(process.argv[1], "utf8")); if (!s.sheets || !Object.keys(s.sheets).length) process.exit(1)' "$work/snapshot.json" ||
    { echo "The workbook's snapshot is empty: the Lab copy stays as it was." >&2; exit 1; }
fi
# snapshot.taken (the time the header's switch shows) is the workbook's, which --db-only leaves as it was; the
# database's own is db-snapshot.taken.
printf '%s\n' "$taken" >"$work/db-snapshot.taken"
[ -n "$db_only" ] || printf '%s\n' "$taken" >"$work/snapshot.taken"

# The places change: Lab stopped, for a moment, when it runs.
running=""
if systemctl --user is-active --quiet "$service" 9>&-; then
  running=1
  systemctl --user stop "$service" 9>&-
fi
# The old files' journals never meet the new database; sheets.sqlite (the assistant's copy) is made again from it.
for name in database.sqlite-wal database.sqlite-shm sheets.sqlite sheets.sqlite-wal sheets.sqlite-shm; do
  rm -f -- "${shared:?}/${name:?}"
done
mv -f -- "$work/database.sqlite" "$shared/database.sqlite"
mv -f -- "$work/db-snapshot.taken" "$shared/db-snapshot.taken"
if [ -z "$db_only" ]; then
  mv -f -- "$work/snapshot.json" "$shared/snapshot.json"
  mv -f -- "$work/snapshot.taken" "$shared/snapshot.taken"
fi
said=""
if [ -n "$running" ]; then
  if [ -n "$no_restart" ]; then said="; $service left stopped (--no-restart)"; else
    systemctl --user start "$service" 9>&-
    said="; $service started again"
  fi
fi
echo "Lab snapshot of $taken in $shared${db_only:+ (database only)}$said."
