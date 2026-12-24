#!/usr/bin/env bash
# The Lab copy back to the release before (shared/previous-release); the live app is not touched:
#   scripts/rollback-lab.sh             from a PC (over ssh) or on claudeclaw
#   scripts/rollback-lab.sh <release>   to that one
#   … --install <release>               what scripts/deploy-lab.sh runs on the server: a new release put in place
# Points `current` at it, installs its unit, restarts ithomiini-lab.service only and waits for /health on Lab's port.
# Run again it goes forward (each time the release left becomes the previous one). Lab's data stays as it is.
# Tests set ITHOMIINI_LAB_ROOT, LAB_SYSTEMD_DIR, LAB_ENV_FILE and LAB_SCRATCH_BIN (its systemctl).
set -euo pipefail
lab="${ITHOMIINI_LAB_ROOT:-/home/ubuntu/ithomiini-lab}"
host="${DEPLOY_HOST:-claudeclaw}"
service="${LAB_SERVICE:-ithomiini-lab.service}"
units="${LAB_SYSTEMD_DIR:-$HOME/.config/systemd/user}"
env_file="${LAB_ENV_FILE:-$HOME/.config/ithomiini/lab.env}"
install=""
if [ "${1:-}" = --install ]; then
  install=1
  shift
fi
target="${1:-}"
case "$target" in .* | -* | *[!A-Za-z0-9._-]*) echo "usage: scripts/rollback-lab.sh [release name]" >&2; exit 2 ;; esac
if [ ! -d "$lab" ] && [ -z "$install" ]; then
  # A PC: the same on the server.
  exec ssh -o BatchMode=yes "$host" "bash $lab/current/scripts/rollback-lab.sh $target"
fi
case "$service" in *lab*) ;; *) echo "Refused: $service is not the Lab service." >&2; exit 1 ;; esac
[ -n "${LAB_SCRATCH_BIN:-}" ] && export PATH="$LAB_SCRATCH_BIN:$PATH"
cd "$lab"
mkdir -p shared/home
exec 9>shared/.install.lock
flock -w 300 9 || { echo "Another Lab install still runs." >&2; exit 1; }

if [ -z "$target" ]; then
  previous="$(cat shared/previous-release 2>/dev/null || true)"
  [ -n "$previous" ] || { echo "No previous Lab release to go back to." >&2; exit 1; }
  target="$(basename "$previous")"
fi
[ -f "releases/$target/server/index.mjs" ] || { echo "No release $lab/releases/$target" >&2; exit 1; }
from="$(readlink current 2>/dev/null || true)"
[ "$from" != "releases/$target" ] || { echo "Lab is already on $target." >&2; exit 1; }

# The settings that keep Lab apart from the live app, checked before anything changes.
[ -f "$env_file" ] || { echo "No $env_file: copy $lab/releases/$target/deploy/lab.env.example there (mode 600) and set LAB_SWITCH_SECRET." >&2; exit 1; }
setting() { sed -n "s/^$1=//p" "$env_file" | tail -n 1 | tr -d "\"'"; }
wrong=""
[ "$(setting LOCAL_MODE)" = 1 ] || wrong="$wrong LOCAL_MODE=1"
[ "$(setting LAB_CHANNEL_MODE)" = 1 ] || wrong="$wrong LAB_CHANNEL_MODE=1"
[ -n "$(setting LAB_STABLE_URL)" ] || wrong="$wrong LAB_STABLE_URL=http://127.0.0.1:8794"
open="$(setting ITHOMIINI_LAB_OPEN_LOGIN)"
[ "${open:-0}" = 0 ] || wrong="$wrong ITHOMIINI_LAB_OPEN_LOGIN=0"
port="$(setting APP_PORT)"
case "$port" in '' | 8794 | *[!0-9]*) wrong="$wrong APP_PORT=8797" ;; esac
for name in DATABASE_PATH SEED_FILE; do
  value="$(setting "$name")"
  case "$value" in
    *..*) wrong="$wrong $name=$lab/shared/…" ;;
    "$lab/shared/"*) [ -s "$value" ] || { echo "No $value yet: scripts/deploy-lab.sh --snapshot makes it." >&2; exit 1; } ;;
    *) wrong="$wrong $name=$lab/shared/…" ;;
  esac
done
[ -z "$wrong" ] || { echo "$env_file must say:$wrong. Lab is unchanged." >&2; exit 1; }

if [ -n "$from" ]; then printf '%s\n' "$from" >shared/previous-release; fi
ln -sfn "releases/$target" current
mkdir -p "$units"
unit="current/deploy/ithomiini-lab.service"
if ! cmp -s "$unit" "$units/$service"; then
  cp "$unit" "$units/$service"
  systemctl --user daemon-reload 9>&-
fi
systemctl --user enable -q "$service" 9>&-
systemctl --user restart "$service" 9>&-
deadline=$(( $(date +%s) + ${LAB_HEALTH_WAIT:-180} ))
until curl -s --max-time 5 "http://127.0.0.1:$port/health" 2>/dev/null | grep -q '"status":"ok"'; do
  if [ "$(date +%s)" -ge "$deadline" ]; then
    echo "Lab on $target does not answer on port $port (journalctl --user -u $service). Stable is not affected." >&2
    [ -z "$from" ] || echo "Back to $(basename "$from"): scripts/rollback-lab.sh" >&2
    exit 1
  fi
  sleep 0.5
done

# After a deploy: the five newest releases stay, and always the current one and the one before.
if [ -n "$install" ]; then
  kept=0
  while IFS= read -r name; do
    kept=$((kept + 1))
    [ "$kept" -gt 5 ] || continue
    case "releases/$name" in "releases/$target" | "$from") continue ;; esac
    rm -rf -- "${lab:?}/releases/${name:?}"
  done < <(ls -1 releases | sort -r)
fi
echo "Lab is on $target (before: $(basename "${from:-none}")); health ok on port $port."
