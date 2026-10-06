---
name: tuios
description: Working inside Nathan's tuios terminal multiplexer — opening and driving panes, starting servers and other long-running processes where he can see them, reading pane output, reporting agent state. Loads tuios's own version-matched guide from the binary and adds Nathan's conventions and the gotchas found so far.
trigger: when $TUIOS_ENV is set, when the user mentions tuios, panes, sessions or windows in a multiplexer, OR whenever you are about to start a server, watcher, test runner or any other long-running process. Never run those with background Bash — they go in a tuios window he can see.
---

# tuios

## First: load the real guide

tuios ships its agent guide inside the binary, so it always matches the installed
version. Read it before driving tuios — don't work from memory:

```sh
tuios --skill              # the core loop: where am I, panes, waiting, state
tuios --skill <topic>      # panes, state, inbox, mail, fleet, tmux, config, errors, recipes
tuios list-verbs <verb>    # exact params for one verb in this build
tuios <command> --help
```

You are inside tuios when `TUIOS_ENV=1`. `TUIOS_PANE_ID` is your own window, and
`TUIOS_SESSION` is the session you are in.

## Nathan's setup

- **One session per repo**, named `org::repo` (e.g. `nhessler::dotfiles`,
  `lolollc::lolo_gifts`). He doesn't use workspaces.
- **One main window per session** (usually the agent). Other windows — server,
  tests — stay **minimized**: running, out of the way, restored on demand.
- Keys, so you can tell him what to press: leader is `Ctrl+\`; window mode is
  `opt+\` (or `opt+esc`). In window mode `m` minimizes and `shift+1`…`9`
  restores minimized window N; `leader m N` does the same from the terminal.
  `leader S` is the session switcher.
- Agent windows name themselves `<folder> - CC [<account>]` (the `claude`
  wrapper does it), so the rail shows the project.

## Long-running processes go where he can see them

He does not want work hidden behind the prompt. For a server, watcher or test
runner:

Verified end to end on 2026-10-06 (note which verbs need `local:`; see
Gotchas):

```sh
S="$TUIOS_SESSION"   # e.g. nhessler::dotfiles

# 1. Named window, no focus steal
tuios new-window -s "$S" server --cwd "$PWD" --no-focus

# 2. TYPE the command into its shell (not as the pane's process), so the shell
#    survives the server stopping and he can restart it. send-text interprets
#    nothing: it needs a REAL trailing newline, so use $'...\n' (bash/zsh).
#    A literal '...\n' types a backslash and never presses Enter.
tuios send-text -s "local:$S" -w server $'mix phx.server\n'

# 3. Wait for readiness — never sleep-and-capture in a loop. --timeout is ms.
tuios wait-for window-output -s "local:$S" -w server --pattern 'Running' --timeout 120000

# 4. Minimize it into his numbered pool
tuios set-window -s "$S" -w server --minimize

# Read output any time
tuios capture-pane -s "local:$S" -w server --lines 40
```

Then tell him the window's name and how to bring it back (`shift+N` in window
mode, or `leader m N`). `wait-for window-output` only matches output printed
*after* it starts, so start it before (or race with) the thing you wait on.

Don't close windows he may still want — ask first. To close one you opened:
`tuios run-command -s "$S" CloseWindow <window-id>`.

## Gotchas found so far

- **`::` in session names collides with tuios's `host::session` syntax**, and
  verbs disagree about the fix (tuios 0.8.x, tested 2026-10-06):

  | Needs `-s "local:$S"` | Works with the bare `-s "$S"` |
  |---|---|
  | `send-text`, `capture-pane`, `wait-for`, `list-windows` | `set-window` (and **rejects** `local:`), `new-window`, `run-command` |

  If a verb says "unknown host", add `local:`; if it says "session local:…
  not found", drop it.
- **`tuios config apply` is refused from an agent pane** (by design). Edit
  `~/.config/tuios/config.toml` if asked, then ask Nathan to run
  `tuios config apply` from a terminal **outside** tuios.
- **`get-config` never reflects `config.toml`** — only session overrides and
  built-in defaults. Don't use it to check a config edit.
- **tuios writes UI toggles back into `config.toml`** (e.g. sidebar `enabled`).
  The file mixes settings with last-clicked state; expect it to change under you.
- **Never quit or kill a session** (`kill-session`, `leader q`, `q` in window
  mode). Ending a session deletes its saved state. Detaching is safe.
- The rail labels agents in *other* sessions as `<session> <workspace>`, not by
  window name. That's tuios's rendering, not a naming failure.
- Config lives in `dot-config/tuios/` in the dotfiles repo (via
  `XDG_CONFIG_HOME`); state is in `~/.local/state/tuios`. The config is
  untracked while tuios is on trial.
