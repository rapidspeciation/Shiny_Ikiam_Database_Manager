#!/usr/bin/env bash
# The Lab copy of the app, from this checkout as it is (committed or not) to claudeclaw: a minute, not the live app's
# full deploy (scripts/deploy.sh). Only ithomiini-lab.service is restarted; the live app is not touched.
#   scripts/deploy-lab.sh                    quick checks and the build here, then the release
#   scripts/deploy-lab.sh --reuse-build      the web/ of the last build
#   scripts/deploy-lab.sh --skip-checks      no syntax, type or Lab tests
#   scripts/deploy-lab.sh --snapshot         Lab's data made again too, from the live app's (--snapshot-db: the database only)
# Back to the one before: scripts/rollback-lab.sh.
# The first time, on claudeclaw: deploy/lab.env.example as ~/.config/ithomiini/lab.env (mode 600), and --snapshot here.
# Tests set LAB_LOCAL=1 with ITHOMIINI_LAB_ROOT, LAB_SYSTEMD_DIR, LAB_ENV_FILE, LAB_SCRATCH_BIN and ITHOMIINI_NODE.
set -euo pipefail
cd "$(dirname "$0")/.."
reuse="" checks=1 snapshot=""
for arg in "$@"; do
  case "$arg" in
    --reuse-build) reuse=1 ;;
    --skip-checks) checks="" ;;
    --snapshot) snapshot=all ;;
    --snapshot-db) snapshot=db ;;
    *) echo "usage: scripts/deploy-lab.sh [--reuse-build] [--skip-checks] [--snapshot | --snapshot-db]" >&2; exit 2 ;;
  esac
done
lab="${ITHOMIINI_LAB_ROOT:-/home/ubuntu/ithomiini-lab}"
host="${DEPLOY_HOST:-claudeclaw}"
service="${LAB_SERVICE:-ithomiini-lab.service}"
case "$service" in *lab*) ;; *) echo "Refused: $service is not the Lab service." >&2; exit 1 ;; esac
case "$lab" in
  /home/ubuntu/ithomiini | /home/ubuntu/ithomiini/*) echo "Refused: $lab is the live app's." >&2; exit 1 ;;
  /*) ;;
  *) echo "ITHOMIINI_LAB_ROOT must be absolute" >&2; exit 1 ;;
esac
# The same as a live release (scripts/deploy.sh `paths`), and the stand-in for the mail command.
paths=(server docs assistant package.json rename-app.commit deploy scripts licenses PRODUCT.md DESIGN.md frontend/src/lib tools/wikiloc tools/identifier tools/whatsapp/bridge-skill tools/lab/fake-gog.sh)

if [ -n "$checks" ]; then
  nice -n 15 node scripts/check.mjs
  nice -n 15 node --test --import ./tests/helpers/no-ai.mjs tests/lab-channel.test.mjs >/dev/null || { echo "tests/lab-channel.test.mjs fails: nothing was deployed." >&2; exit 1; }
fi
if [ -n "$reuse" ]; then
  [ -f web/index.html ] && [ -f server/instructions-history.json ] || { echo "No build to use again (web/, server/instructions-history.json): run without --reuse-build." >&2; exit 1; }
  if [ -n "$(find frontend/src frontend/public frontend/index.html -newer web/index.html -print -quit)" ]; then
    echo "Note: the frontend's sources are newer than the build in web/." >&2
  fi
else
  nice -n 15 node scripts/instructions-history.mjs
  (cd frontend && nice -n 15 npx vite build)
fi

cache="${ITHOMIINI_DEPLOY_CACHE:-$HOME/.cache/ithomiini-deploy}"
mkdir -p "$cache"
stage="$(mktemp -d "$cache/lab-release.XXXXXX")"
ssh_opts=(-o BatchMode=yes -o ControlMaster=auto -o "ControlPath=$cache/ssh-%C" -o ControlPersist=60)
finish() {
  rm -rf -- "${stage:?}"
  [ -n "${LAB_LOCAL:-}" ] || ssh "${ssh_opts[@]}" -O exit "$host" 2>/dev/null || true
}
trap finish EXIT
# This checkout's files, new ones too, never an ignored one (a local setting, a secret).
(
  umask 077
  git ls-files -z --cached --others --exclude-standard -- "${paths[@]}" |
    while IFS= read -r -d '' file; do if [ -f "$file" ]; then printf '%s\0' "$file"; fi; done |
    tar --null --no-recursion -T - -cf - | tar -xf - -C "$stage"
)
cp -a web "$stage/"
cp -a server/instructions-history.json "$stage/server/"
changed="$(git status --porcelain -- "${paths[@]}" frontend/src frontend/public | grep -c . || true)"
release="$(date -u +%Y%m%dT%H%M%SZ)"
printf '{"release":"%s","commit":"%s","uncommittedFiles":%s}\n' "$release" "$(git rev-parse HEAD)" "$changed" >"$stage/.lab-release.json"

dest="$lab/releases/$release"
# on_lab <script> [arguments]: runs a script of the release where Lab is, over the one connection.
on_lab() {
  local command="bash" word
  for word in "$@"; do command="$command $(printf %q "$word")"; done
  if [ -n "${LAB_LOCAL:-}" ]; then bash -c "$command"; else ssh "${ssh_opts[@]}" "$host" "$command"; fi
}
if [ -n "${LAB_LOCAL:-}" ]; then
  mkdir -p "$lab/releases"
  [ ! -e "$dest" ] || { echo "$dest exists already" >&2; exit 1; }
  rsync -rlpD --checksum --link-dest="$lab/current/" "$stage/" "$dest/"
else
  rsync -rlpD --checksum --link-dest="$lab/current/" -e "ssh ${ssh_opts[*]}" \
    --rsync-path="mkdir -p '$lab/releases' && test ! -e '$dest' && rsync" "$stage/" "$host:$dest/"
fi
echo "Uploaded $release ($(git rev-parse --short HEAD), $changed uncommitted files)."

# The data first: the new release starts on it. (The script stops the Lab service only; the install below starts it.)
case "$snapshot" in
  all) on_lab "$dest/scripts/lab-snapshot.sh" --no-restart ;;
  db) on_lab "$dest/scripts/lab-snapshot.sh" --db-only --no-restart ;;
esac
# The switch is rollback-lab.sh's, from the new release: one way to change `current`, with the same checks both ways.
on_lab "$dest/scripts/rollback-lab.sh" --install "$release" || {
  [ -z "$snapshot" ] || echo "Lab may still be stopped after its snapshot: systemctl --user start $service, on the server." >&2
  exit 1
}
