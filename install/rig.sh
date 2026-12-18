#!/usr/bin/env bash
# Start, stop and inspect an installed Triggerfish without Bosun. It starts
# whatever has been built, so the same script serves both tiers:
#
#   install/rig.sh up       the pages on :3023 (with /geode/), and, if built,
#                           amphora (:3024), diaphus, architeuthis (:3012)
#                           and limulus (:3036)
#   install/rig.sh down     stop them
#   install/rig.sh status   what is listening, port by port
#
# Logs go to <root>/logs/<service>.log, pids to <root>/run/, where <root> is
# the Atlantis root, three levels above this checkout. The toolchain (node,
# erl) must be on PATH: run it inside the nix shell, or with those installed.
#
# On the author's machine Bosun runs all of this instead
# (ShapedSteer/bosun/fixtures/atlantis/compose.yml); do not run both.
set -uo pipefail
here="$(cd "$(dirname "$0")" && pwd)"
root="$(cd "$here/../../../.." && pwd)"
LC="$root/music/live-coding"
logs="$root/logs"; run="$root/run"
mkdir -p "$logs" "$run" "$HOME/.atlantis"   # architeuthis keeps its stage texts there

start() { # name cwd command...
  local name=$1 cwd=$2; shift 2
  if [ -f "$run/$name.pid" ] && kill -0 "$(cat "$run/$name.pid")" 2>/dev/null; then
    echo "$name already running (pid $(cat "$run/$name.pid"))"; return
  fi
  # `cd || exit;` rather than `cd &&`: backgrounding an AND-list forks a
  # subshell, so $! was that subshell, not the service, and `down` left every
  # service running (installing-triggerfish#4).
  (cd "$cwd" || exit; nohup "$@" >"$logs/$name.log" 2>&1 & echo $! >"$run/$name.pid")
  echo "$name started (pid $(cat "$run/$name.pid")), log $logs/$name.log"
}

stop() {
  local f name pid
  for f in "$run"/*.pid; do
    [ -e "$f" ] || continue
    name=$(basename "$f" .pid); pid=$(cat "$f")
    kill "$pid" 2>/dev/null && echo "$name stopped" || echo "$name was not running"
    rm -f "$f"
  done
}

listening() { # proto port
  lsof -nP -i"$1":"$2" ${3:+-sTCP:LISTEN} >/dev/null 2>&1 && echo up || echo DOWN
}

case "${1:-}" in
  up)
    if [ -x "$root/music/diaphus/target/release/diaphus" ]; then
      start diaphus "$root/music/diaphus" ./target/release/diaphus
      sleep 1
    fi
    if [ -f "$LC/architeuthis/ebin/main@ps.beam" ]; then
      start architeuthis "$LC/architeuthis" \
        env ERL_LIBS=_build/default/lib erl -pa ebin -noshell -eval 'F = main@ps:main(), F()'
    fi
    # the store the machines' Library drawers keep in, at <root>/amphora.duckdb
    if [ -f "$LC/amphora/output/Amphora.Main/index.js" ]; then
      start amphora "$LC/amphora" env AMPHORA_PORT=3024 AMPHORA_DB="$root/amphora.duckdb" node run.js
    fi
    # one origin for every page: Triggerfish's public/, geode-web's web/ at
    # /geode/ (the Geode synths), Limulus behind /limulus/
    start pages "$LC/triggerfish" "$root/static-httpd/static-httpd" \
      -port 3023 -root "$LC/triggerfish/public" \
      -mount /geode/="$root/music/geode-web/web" \
      -proxy /limulus/=http://localhost:3036 -proxy /limulus=http://localhost:3036
    if [ -d "$LC/limulus/node_modules" ]; then
      start limulus "$LC/limulus" env PORT=3036 node server.mjs
    fi
    ;;
  down) stop ;;
  status)
    echo "pages         tcp 3023   $(listening TCP 3023 1)"
    echo "amphora       tcp 3024   $(listening TCP 3024 1)"
    echo "architeuthis  tcp 3012   $(listening TCP 3012 1)"
    echo "diaphus       udp 57122  $(listening UDP 57122)"
    echo "limulus       tcp 3036   $(listening TCP 3036 1)"
    ;;
  *) echo "usage: $0 up|down|status"; exit 2 ;;
esac
