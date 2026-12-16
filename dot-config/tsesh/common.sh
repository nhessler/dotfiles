# Shared by tsesh's scripts: sesh-style session picking for tuios, behind
# tuios's leader s (pick) and leader l (last), and `nh open` outside Rex. In
# Rex, seshi has its own (~/.config/seshi: sessions-pick and open); tsesh
# goes when tuios does.
#
# The project list and the picker's look are seshi's (sessions.sh); tsesh
# redefines its four session functions -- session_status, sessions,
# current_session and go_to -- with tuios versions.
#
# tuios needs 0.9.0+: `tuios switch-session --create --cwd` moves a client
# to a session in place (creating it if needed), and `tuios new --cwd` makes
# one in a folder. The after-attach hook (which runs on every switch) records
# each client's current and previous session, for leader l.
#
# State, per client pid, in $state:
#   client.<pid>    current=<session> prev=<session>

. "$HOME/.config/seshi/sessions.sh"

state="${XDG_STATE_HOME:-$HOME/.local/state}/tsesh"
mkdir -p "$state"

# Open sessions, most recent first, as name<TAB>status: the most urgent state
# of the session's agents (see sessions.sh).
session_status() {
  tuios ls --json 2>/dev/null | jq -r '
    sort_by(-.last_active)[] |
    [.windows[]?.agent_state // "none"] as $s |
    [.name,
     if   any($s[]; . == "needs_input" or . == "errored") then "need"
     elif any($s[]; . == "idle" or . == "done")           then "wait"
     elif any($s[]; . == "working")                       then "work"
     else "none" end] | @tsv'
}

sessions() { tuios ls --json 2>/dev/null | jq -r 'sort_by(-.last_active) | .[].name'; }

has_session() { sessions | grep -qxF "$1"; }

# The session on screen in this tuios pane, or nothing outside tuios.
current_session() { echo "${TUIOS_ENV:+$TUIOS_SESSION}"; }

# Show session $1 (creating it in folder $2 if it doesn't exist; a $1 of "+"
# always creates a new one, see new_session_name). Inside tuios -- $3 is the
# session on screen -- the client showing $3 switches in place; outside,
# this attaches (and so replaces this process).
go_to() {
  [ "$1" = + ] && set -- "$(new_session_name)" "$2" "$3"
  if [ -n "$3" ]; then
    tuios switch-session -s "$3" --create ${2:+--cwd "$2"} "$1"
  else
    has_session "$1" || tuios new "$1" ${2:+--cwd "$2"} --detach >/dev/null || return 1
    exec tuios attach "$1"
  fi
}
