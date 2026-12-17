# seshi's session picker, shared by its front ends: sessions-pick (leader s
# in Rex) and open (`nh open` in Rex). Sourced, not run. It lists your
# projects and open sessions and goes to one, and reaches the multiplexer
# only through `seshi pick`, which lists, makes and switches sessions.
#
# tuios's tsesh (~/.config/tsesh) sources this too, for the project list
# and the picker's look, and redefines the four session functions marked
# below with its own tuios versions. It goes when tuios does.

seshi="$HOME/.config/seshi/bin/seshi"

# Projects come from nh (`nh projects`): every ~/Projects/<org>/<repo>, plus
# the externals in nh's registry (name=path lines, e.g. BuJo). Read directly,
# not via `nh`, to keep the picker fast.
registry="$HOME/.local/state/nh/projects"
projects_root=$(cd "$HOME/Projects" 2>/dev/null && pwd -P)

# Registered projects outside ~/Projects, as name<TAB>dir. (Entries inside
# it are there for nh caddy; the folder scan already covers them.)
externals() {
  [ -f "$registry" ] || return 0
  local name path
  while IFS='=' read -r name path; do
    [ -n "$name" ] && [ -d "$path" ] || continue
    [ "$(dirname "$(dirname "$path")")" = "$projects_root" ] && continue
    printf '%s\t%s\n' "$name" "$path"
  done < "$registry"
}

# The project containing a folder, as name<TAB>root: ~/Projects/<org>/<repo>
# is "org › repo"; a registered external is its registered name. Fails for a
# folder in no project.
project_for() {
  local p rest org repo name path
  p=$(cd "$1" 2>/dev/null && pwd -P) || return 1
  case $p/ in
    "$projects_root"/*/*/*)
      rest=${p#"$projects_root/"}
      org=${rest%%/*}; rest=${rest#*/}; repo=${rest%%/*}
      printf '%s › %s\t%s\n' "$org" "$repo" "$projects_root/$org/$repo"
      return 0
      ;;
  esac
  while IFS=$'\t' read -r name path; do
    case $p/ in "$path"/*) printf '%s\t%s\n' "$name" "$path"; return 0 ;; esac
  done < <(externals)
  return 1
}

# Every project as name<TAB>dir: the externals, then the ~/Projects repos
# most-used first (zoxide score; 0 if zoxide has never seen one). A repo's
# name comes straight from its path ("org › repo", as project_for gives),
# not a project_for per repo, to keep the picker quick.
projects() {
  externals
  {
    zoxide query --list --score 2>/dev/null
    echo ---
    for dir in "$projects_root"/*/*/; do echo "${dir%/}"; done
  } | awk '
    $0 == "---" { repos = 1; next }
    !repos      { s = $1; sub(/^ *[0-9.]+ /, ""); score[$0] = s; next }
                { print ($0 in score ? score[$0] : 0), $0 }
  ' | sort -rn | awk -v root="$projects_root/" '{
    sub(/^[0-9.]+ /, "")
    split(substr($0, length(root) + 1), part, "/")
    printf "%s › %s\t%s\n", part[1], part[2], $0
  }'
}

# Session function (tsesh redefines it): open sessions, most recent first,
# as name<TAB>status, the most urgent state of the session's agents -- need
# (blocked on a question, or errored), wait (idle or done: waiting for your
# next message), work, or none.
session_status() { "$seshi" pick list 2>/dev/null; }

# Session function (tsesh redefines it): open sessions' names, most recent
# first.
sessions() { session_status | cut -f1; }

# Session function (tsesh redefines it): the session on screen in this
# terminal, or nothing.
current_session() { "$seshi" pick here 2>/dev/null; }

# ANSI color for a session_status state. Its own function because macOS's
# /bin/bash (3.2) can't parse a `case` inside $( ... ), where it's needed.
status_color() {
  case $1 in
    need) echo 31 ;;
    wait) echo 33 ;;
    work) echo 32 ;;
    *)    echo 90 ;;
  esac
}

# The picker's rows, as display<TAB>name<TAB>dir: open sessions (most recent
# first; $1, the current one, first of all and marked ▶), each dotted in its
# agents' color, then "+ new session", then the projects that have no
# session yet (dir is empty for an open session). Colors are slots that are
# true in his Monokai theme: 31 pink, 33 yellow, 32 green, 90 gray (it has
# no red). The awk at the end drops repeated names, and so the projects
# that already have a session, since sessions come first.
picker_rows() {
  local status s st c name dir icon
  status=$(session_status)
  # Current session first (a busy agent elsewhere can out-rank it on recency).
  status=$(awk -F'\t' -v cur="$1" '$1 == cur { print; next } { rest = rest $0 "\n" }
                                  END { printf "%s", rest }' <<<"$status")
  {
    while IFS=$'\t' read -r s st; do
      [ -n "$s" ] || continue
      c=$(status_color "$st")
      icon='●'; [ "$s" = "$1" ] && icon='▶'
      printf '\e[%sm%s\e[0m \e[97m%s\e[0m\t%s\t\n' "$c" "$icon" "$s" "$s"
    done <<<"$status"
    # Between the sessions and the projects: always a fresh session in ~, for
    # work that isn't (yet) a project. Its name "+" tells go_to to make one
    # up (not empty: read with a tab IFS drops an empty field). Blue: it's an
    # action.
    printf '\e[36m+\e[0m new session\t+\t%s\n' "$HOME"
    projects | while IFS=$'\t' read -r name dir; do
      printf '\e[90m○\e[0m %s\t%s\t%s\n' "$name" "$name" "$dir"
    done
  } | awk -F'\t' '!seen[$2]++'
}

# A session name not yet taken: home, home 2, home 3, ...
new_session_name() {
  local taken name=home n=1
  taken=$(sessions)
  while grep -qxF "$name" <<<"$taken"; do
    n=$((n + 1)); name="home $n"
  done
  echo "$name"
}

picker_header=$'\e[31m●\e[0m needs you  \e[33m●\e[0m waiting  \e[32m●\e[0m working  \e[90m●\e[0m no agent  ▶ here'

# Every fzf color from his Ghostty Monokai Classic palette, so nothing falls
# back to fzf's own 256-color defaults. ANSI slots follow the terminal's
# palette (6 blue #66d9ef, 8 gray #6e7066, 7/15 white, 5 purple); the one
# literal is the selected-row ground, Monokai's line highlight. seshi's
# other pickers (jobs-pick, mail-board) use the same.
picker_colors='fg:8,fg+:15:bold,bg+:#3e3d32,hl:6,hl+:6:bold,query:15,prompt:6,pointer:6,marker:5,header:7,info:8,separator:8,scrollbar:8,spinner:6,border:8,gutter:-1'

# fzf over picker rows on stdin. Prints the choice as name<TAB>dir; fails
# if cancelled. The cursor starts below the ▶ row, if there is one. Any
# arguments go on to fzf.
# --sync + start (not load): keys pressed before the list is up (arrows
# included) are applied after the cursor is placed, instead of the cursor
# placement undoing them. fzf keeps the cursor's row as the query changes,
# so typing would leave it on the second match, not the best one: change
# sends it back to the first.
pick_fzf() {
  local rows start=1 pick
  rows=$(cat)
  case ${rows%%$'\n'*} in *▶*) start=2 ;; esac
  pick=$(printf '%s\n' "$rows" |
    fzf --ansi --reverse --no-sort --delimiter=$'\t' --with-nth=1 \
        --prompt='session> ' --sync --bind="start:pos($start)" --bind=change:first \
        --header="$picker_header" --color="$picker_colors" "$@"
  ) || return 1
  printf '%s\n' "${pick#*$'\t'}"
}

# The whole picker, in this terminal ($1: the current session, if any; any
# more arguments go to fzf).
choose() { picker_rows "$1" | pick_fzf "${@:2}"; }

# Session function (tsesh redefines it): show session $1, making it with a
# shell in folder $2 if it isn't there (a $1 of "+" always makes a new one,
# see new_session_name). seshi notes the session being left -- the pane in
# SESHI_FROM, which leader s passes, else this terminal -- lands on the
# pane left there, or its master, and switches the app: SESHI_CLIENT, else
# the one showing the session left.
go_to() {
  [ "$1" = + ] && set -- "$(new_session_name)" "$2"
  "$seshi" pick go "$1" ${2:+--dir "$2"} ${SESHI_FROM:+--from "$SESHI_FROM"} \
    ${SESHI_CLIENT:+--client "$SESHI_CLIENT"}
}
