#!/bin/bash
# seshi test adapter: the Rex adapter's tests (test/adapter_test.lua), run
# against a throwaway Rex server that this starts and stops -- never yours.
# bin/seshi runs it for `seshi test adapter`.
#
# How it keeps away from your server:
# - The throwaway has its own socket and state folder (in seshi's state
#   folder, removed after), loads no saved sessions and saves none
#   (--restore=false), and reads an empty config (test/rex-config.lua), so
#   Rex's init.lua -- its keys, and the watcher it starts -- never loads.
# - It, and every rex call here, runs without REX_SERVER, REX_BLOCK,
#   REX_SESSION and REX_CLIENT (they name your server and this pane), and
#   with its own XDG_STATE_HOME and XDG_DATA_HOME: seshi's state, and its
#   shells' fish history and zoxide data, stay in the throwaway folder.
# - Every call names the throwaway (-S), with --autostart=false, so a
#   mistake fails rather than reaching or starting another server.
# - Before the tests, it checks that the server answering is the process
#   it started (pid and instance ID). The tests check again, and that it
#   began with no sessions.
# - It's stopped by its process ID, never with `rex server stop`: in a Rex
#   terminal that stops the server REX_SERVER names, yours.
# - Your server's pid, instance and sessions (IDs, names, pane IDs) are
#   recorded before and after; any difference fails the run (exit 3).
set -u

root=$(cd "$(dirname "$0")/.." && pwd)
dir=${XDG_STATE_HOME:-$HOME/.local/state}/seshi/test-rex.$$
addr=unix://$dir/rex.sock
pid=

say() { printf '%s\n' "$*" >&2; }

# rex, as your terminal's commands reach it (yours), or the throwaway's.
yours_rex() { rex --autostart=false "$@"; }
throwaway_env() {
  env -u REX_SERVER -u REX_BLOCK -u REX_SESSION -u REX_CLIENT \
    XDG_STATE_HOME="$dir/xdg-state" XDG_DATA_HOME="$dir/xdg-data" "$@"
}
throwaway_rex() { throwaway_env rex -S "$addr" --autostart=false "$@"; }

# Your server, as lines: its pid and instance, then each session's ID,
# name and pane IDs. Nothing if it isn't running.
yours() {
  local sid label
  yours_rex api call server.status 2>/dev/null | jq -c '{pid, instance_id}' || return 0
  yours_rex api call session.list 2>/dev/null | jq -r '.sessions[] | [.session_id, .label] | @tsv' |
    while IFS=$'\t' read -r sid label; do
      printf '%s\t%s\t' "$sid" "$label"
      yours_rex api call session.list_blocks "$(jq -nc --arg s "$sid" '{session_id: $s}')" 2>/dev/null |
        jq -c '[.blocks[].block_id] | sort'
    done
}

# Stop the throwaway by the pid this started: TERM, then KILL after 10s.
stop_throwaway() {
  [ -n "$pid" ] || return 0
  if kill -0 "$pid" 2>/dev/null; then
    kill -TERM "$pid" 2>/dev/null
    for _ in $(seq 100); do
      kill -0 "$pid" 2>/dev/null || break
      sleep 0.1
    done
    kill -0 "$pid" 2>/dev/null && kill -KILL "$pid" 2>/dev/null
  fi
  wait "$pid" 2>/dev/null
  pid=
}
# shellcheck disable=SC2329  # the EXIT trap runs it
cleanup() {
  stop_throwaway
  case $dir in */seshi/test-rex.*) rm -rf "$dir" ;; esac
}
trap cleanup EXIT

before=$(yours)
mine_pid=$(head -1 <<<"$before" | jq -r '.pid // empty' 2>/dev/null)
mine_instance=$(head -1 <<<"$before" | jq -r '.instance_id // empty' 2>/dev/null)

mkdir -p "$dir"
# A plain command, not throwaway_env: a function run with & is a subshell,
# and $! would be its pid, not the server's. env execs rex, so here it is.
env -u REX_SERVER -u REX_BLOCK -u REX_SESSION -u REX_CLIENT \
  XDG_STATE_HOME="$dir/xdg-state" XDG_DATA_HOME="$dir/xdg-data" \
  rex server run --listen "$addr" --state-dir "$dir/server" --restore=false \
  --config "$root/test/rex-config.lua" --log-level warn >"$dir/server.log" 2>&1 &
pid=$!

up=
for _ in $(seq 100); do
  kill -0 "$pid" 2>/dev/null || break
  if throwaway_rex api call server.status >/dev/null 2>&1; then up=1; break; fi
  sleep 0.1
done
if [ -z "$up" ]; then
  say "seshi: the throwaway Rex server didn't come up; its log:"
  cat "$dir/server.log" >&2
  exit 1
fi

status=$(throwaway_rex api call server.status)
got_pid=$(jq -r .pid <<<"$status")
got_instance=$(jq -r .instance_id <<<"$status")
if [ "$got_pid" != "$pid" ] || [ "$got_pid" = "$mine_pid" ] || [ "$got_instance" = "$mine_instance" ]; then
  say "seshi: refusing: the server at $addr is pid $got_pid (instance $got_instance),"
  say "       not the throwaway this started (pid $pid)"
  exit 1
fi
say "throwaway Rex server: pid $pid, instance $got_instance"

if [ -t 1 ]; then color=true; else color=false; fi
args=$(jq -n --arg root "$root" --arg cwd "$PWD" --argjson color "$color" \
  --argjson pid "$pid" --arg instance "$got_instance" \
  '{root: $root, cwd: $cwd, color: $color, argv: ["adapter"],
    throwaway: {pid: $pid, instance: $instance}}') || exit 1
# shellcheck disable=SC1010  # do is rex's subcommand, not the shell's
throwaway_rex do "$root/test/run.lua" --args "$args" \
  2> >(grep -v -E '^(running|listening): .*Ctrl-C to stop$' >&2)
code=$?

stop_throwaway
after=$(yours)
if [ "$before" != "$after" ]; then
  say "seshi: YOUR Rex server changed during the run (before <, after >):"
  diff <(printf '%s\n' "$before") <(printf '%s\n' "$after") >&2
  exit 3
fi
if [ -n "$mine_pid" ]; then
  say "your Rex server: unchanged (pid $mine_pid, $(($(wc -l <<<"$before") - 1)) sessions, same panes)"
fi
exit $code
