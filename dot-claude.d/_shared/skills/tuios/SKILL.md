---
name: tuios
description: Working inside Nathan's tuios terminal multiplexer — opening and driving panes, starting servers and other long-running processes where he can see them, reading pane output, reporting agent state. Loads tuios's own version-matched guide from the binary and adds Nathan's conventions and the gotchas found so far.
when_to_use: ONLY in a tuios pane, that is when $TUIOS_ENV is set (the session-start note says "You run in tuios pane …"), or when the user mentions tuios. There, ALSO whenever you are about to start a server, watcher, test runner or any other long-running process; never run those with background Bash, they go in a tuios window Nathan can see. In a Rex terminal ($REX_BLOCK set, no $TUIOS_ENV) use the rex skill instead. If unsure which you're in, run `fish -c _nh_mux`.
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

- **One session per repo**, named `org › repo` — spaces around U+203A (e.g.
  `nhessler › dotfiles`, `lolollc › lolo_gifts`); anything outside
  `~/Projects` is just its folder name (`BuJo`). **One workspace per
  session**. All of a
  project's windows — agent, server, tests — are tiled together in that one
  workspace. Don't create or move things to other workspaces.
- He minimizes windows to get them out of the way (his call, not your
  default), so a window existing doesn't mean he can see it. **Visible means
  not minimized.**
- Layout: sessions start in **master-stack** (`startup.layout`), shaped by
  the layout watcher below. `leader L enter` swaps the focused window into
  the master slot. UNVERIFIED: whether a window opened with `--no-focus`
  lands in the stack or takes the master.
- Keys, so you can tell him what to press: leader is `Ctrl+\`; window mode is
  `opt+\` (or `opt+esc`). In window mode `m` minimizes and `shift+1`…`9`
  restores minimized window N; `leader m N` does the same from the terminal.
  `leader s` is his session picker (as in tmux + sesh; its `+ new session`
  row always makes a fresh session in `~` named `home`, `home 2`, ...) and `leader l` the
  last session, both from **tsesh** (`~/.config/tsesh/`); `leader S`
  is tuios's scrollback browser and `leader [` copy mode. From a pane,
  `nh open <project>` (`nh projects open`) switches his window to that
  project's session, creating it if needed: use that rather than inventing
  a session name.
- A layout watcher (`~/.config/tuios/layout/`) reshapes master-stack
  sessions on its own: 2 windows → master right at 60%, 3+ → master
  centered at 40% when the side columns get ≥ 80 columns, else right at 60%
  with the rest stacked. Don't fight it with manual layout commands; name
  any popup you open (`tuios popup --name ...`) and add the name to
  `TUIOS_LAYOUT_IGNORE` if it shouldn't count as a window.

## Window names: name the job, not the window

- A window gets a custom name **only while it has a standing job**, from one
  fixed vocabulary used in every project: `server`, `tests`, `build` (and
  `logs` if needed). Same names in every session, so "run it in the tests
  window" works anywhere without looking anything up.
- **A named window does only its job.** `tests` runs tests, `server` runs
  the server, `build` runs builds. Never borrow one because it happens to be
  free, and never chain a second job onto its command line
  (`vitest run; npm run build` in `tests` is a build in the tests window).
- **Unnamed windows are for random commands**: a migration, `mix
  deps.get`, a one-off script. Use the session's unnamed window; open one
  only if the session has none.
- Unnamed shells show their live title,
  which fish keeps current (`~/P/n/convivial-confs`, or the running
  command). An unnamed window reads as "free to use."
- Agent windows name themselves `<folder> - CC [<account>]` (the `claude`
  wrapper does it), so the rail shows the project.
- No category prefixes (`srv:`, `run:`): with 4–6 windows a session they add
  characters, not information.
- When the job ends, clear the name: `tuios set-window -s "$S" -w <window>
  --name ""` reverts it to the live title. The output line's last word
  (`restored`/`minimized`) is just the window's current state; renaming
  doesn't un-minimize (verified on 0.9.0, 2026-10-10). A pane whose shell
  hasn't set a title yet keeps showing the old name until it does.

## Long-running processes go where he can see them

He does not want work hidden behind the prompt. Servers, watchers and test
runners get their own **named** window in the current session, **tiled and
visible** by default. Minimize only when he asks.

He minimizes the `tests` window between runs, so checking once per session
isn't enough ("please check on every test run"). Make `--restore` part of
**every** run; it does nothing to a window that's already visible.

Everything below was verified end to end on tuios 0.8.5 (2026-10-07). Always
quote `"$S"` — session names contain spaces.

### The trap: `wait-for window-output` searches scrollback

By default it matches against **recent output including scrollback**, so a
pattern that's *already* in the pane from an earlier run matches **instantly**
— a false "done". The verb's `source=visible` option would avoid that, but the
**CLI has no `--source` flag**. Never wait for a pattern that may already be
in the pane. Also: when testing a wait, don't put the pattern in the command
you type — the typed command line itself will match. (`printf "RE%s" ADY`
prints `READY` without the command containing it.)

### Common setup

```sh
S="$TUIOS_SESSION"   # e.g. "nhessler › dotfiles" -- always quote it

# Named window, no focus steal. Address it by name from here on.
tuios new-window -s "$S" tests --cwd "$PWD" --no-focus

# The pane's finished-command count. Read it BEFORE sending a command.
cmdseq() { tuios list-windows -s "$S" --json \
  | jq -r --arg w "$1" '.windows[] | select(.display_name==$w) | .command_seq'; }
```

`send-text` interprets nothing: end with a **real** newline via `$'...\n'`
(bash/zsh). A literal `'...\n'` types a backslash and never presses Enter.
Always TYPE into the shell rather than making the command the pane's process,
so the shell survives and he can rerun or restart it.

### Commands that finish (tests, builds)

Same recipe for every job; only the window changes. Tests go in `tests`,
builds in `build`, one-offs in the unnamed window -- see the naming rules.

```sh
w=tests                                               # or build, or ...
tuios set-window -s "$S" -w "$w" --restore            # every run, not once
n=$(cmdseq "$w")
tuios send-text -s "$S" -w "$w" $'mix test\n'
tuios wait-for command-finished -s "$S" -w "$w" --command-seq "$n" --timeout 600000
tuios capture-pane -s "$S" -w "$w" --last-command     # only that run's output
```

`--command-seq` is race-free: it matches once the pane has finished more than
`$n` commands, even if the command finished before the wait started. The
result line reports the **exit code**. Relies on the shell marking commands
(fish does; `list-windows` shows `marks_commands: true`). `--timeout` is ms.

- **The panes run fish, not bash.** fish rejects the whole line at parse
  time for `$?` (fish: `$status`), `${VAR}`, `$((...))`, and bash
  `for ...; do`/`if ...; then` blocks (checked with `fish -n` on fish
  4.9.3). `$(...)`, `&&`, `2>&1` and `VAR=x cmd` are fine. On a parse error
  nothing runs, so the count never moves and the wait sits out its whole
  timeout: a "10-minute build" that never started (reported by another
  agent, 2026-10-12). Write fish syntax, and check the pane
  (`capture-pane --lines 5`) if a wait runs long.
- **A brand-new window reports `command_seq: 0` and `marks_commands: false`
  until its shell has printed a prompt** (reported, 2026-10-12). Before
  reading `cmdseq` on a window you just opened, wait for `marks_commands`
  to turn true.

### Long-running processes (servers never finish)

Clear the window first — in tuios `clear` also empties the scrollback, so old
readiness text can't match — and wait for the clear itself to finish, so the
readiness wait can't race it:

```sh
n=$(cmdseq server)
tuios send-text -s "$S" -w server $'clear\n'
tuios wait-for command-finished -s "$S" -w server --command-seq "$n" --timeout 10000
tuios send-text -s "$S" -w server $'mix phx.server\n'
tuios wait-for window-output -s "$S" -w server --pattern 'Running' --timeout 120000
```

`clear` erases that window's history; fine for a window you're (re)starting a
server in, but ask before clearing a window he's been using.

To **restart** a running server without wiping its history, interrupt it,
wait for the command to finish, re-type it, then poll the port instead of
waiting on output (reported working by another agent, 2026-10-10):

```sh
n=$(cmdseq server)
tuios send-text -s "$S" -w server $'\x03'
tuios wait-for command-finished -s "$S" -w server --command-seq "$n" --timeout 30000
tuios send-text -s "$S" -w server $'mix phx.server\n'
for i in $(seq 60); do curl -s -o /dev/null localhost:4000 && break; sleep 1; done
```

### Reading output

```sh
tuios capture-pane -s "$S" -w server --scrollback --lines 40   # the tail
```

Without `--scrollback`, `--lines` only trims the **visible screen**, not the
history.

### Hiding and closing

If he wants a window out of the way: `tuios set-window -s "$S" -w server --minimize`,
and tell him how to bring it back (`shift+N` in window mode, or `leader m N`).

Don't close windows he may still want — ask first. To close one you opened:
`tuios run-command -s "$S" CloseWindow <window-id>`.

## Gotchas found so far

- **Never use `:` or `/` in a session name.** tuios reads `host::session`
  (and `:` generally) as a remote host, so most verbs fail with "unknown
  host"; `/` is refused outright. Sessions used to be `org::repo` and were
  renamed on 2026-10-07. If `$TUIOS_SESSION` still holds a `::` name, your
  pane predates the rename: tuios keeps the old name reaching the session
  for existing panes, but the CLI still needs `-s "local:$S"` for
  `send-text`, `capture-pane`, `wait-for` and `list-windows` there (and
  `set-window` rejects `local:`). Better: ask him to restart that shell.
- **`tuios config apply` is refused from an agent pane** (by design). Edit
  `~/.config/tuios/config.toml` if asked, then ask Nathan to run
  `tuios config apply` from a terminal **outside** tuios.
- **`get-config` never reflects `config.toml`** — only session overrides and
  built-in defaults. Don't use it to check a config edit.
- **tuios writes UI toggles back into `config.toml`** (e.g. sidebar `enabled`).
  The file mixes settings with last-clicked state; expect it to change under you.
- **A pane can get stuck inside a bracketed paste** (reported by another
  agent on tuios 0.8.5, 2026-10-07, after `send-text` ran `mix precommit` in
  a fish pane). The tell: his typing shows as literal escape text — terminal
  replies like `^[]11;rgb:…^G` or `^[[29;1R`, and kitty key codes like
  `^[[13u` for Enter — and a `send-text` of `$'\x03'` appears as a literal
  `^C` instead of interrupting. fish is treating everything as pasted text.
  Fix — end the paste, then clear the line:

  ```sh
  tuios send-text -s "$S" -w <window> $'\e[201~'
  tuios send-text -s "$S" -w <window> $'\x15'
  tuios capture-pane -s "$S" -w <window> --lines 3   # expect a clean prompt
  ```

  Popping the kitty keyboard mode (`printf '\e[<99u'`) does NOT fix it, and
  fish then runs the garbage line. The fix is harmless on a healthy shell
  (verified), so apply it freely. Cause unknown: plain `send-text` doesn't
  open a paste, and injecting `$'\e[200~'` did not reproduce it. If you
  reproduce it, record what opened the paste.
- **Never quit or kill a session** (`kill-session`, `leader Q`, `Q` in window
  mode; quit is on shift+Q in his config). Ending a session deletes its
  saved state. Detaching is safe. Lowercase `leader q` is the pane labels
  (`display_panes`): a big number on each pane, type it to focus.
- **A restored pane keeps its scrollback.** After a daemon restart
  (`kill-server`, then `nh open`), each pane comes back with
  `TUIOS_RESTORED=1` and a fresh shell, but its old scrollback is still
  there, despite the guide's "scrollback is empty" (seen on 0.11.0,
  2026-10-29). Don't read that history as output from this run.
- **To reach an agent on the other account, use tuios.** `ListAgents` and
  `SendMessage` only see sessions on your own account (nh or ll); tuios
  reaches any agent pane.
- **In another session, address the agent by selector, not `-s -w`.**
  `--from` defaults to your own pane (`$TUIOS_PANE_ID`) and is looked up in
  the *target's* session, so `ask-agent`/`send-agent-message -s <session>
  -w <window>` fails with "no window found matching <your pane id>" whether
  or not you pass `--from`. Instead, run
  `tuios list-agents --select 'session:<glob> name:<glob>'`, check it lists
  just the one pane, then send with the same `--select` plus the
  `--confirm` token it printed (`send-agent-message` verified 2026-10-29).
  A selector send can't take `--reply-to`, so a reply sent that way starts
  a new thread. `tuios --skill fleet` has the selector terms.
- The rail labels agents in *other* sessions as `<session> <workspace>`, not by
  window name. That's tuios's rendering, not a naming failure.
- Config lives in `dot-config/tuios/` in the dotfiles repo (via
  `XDG_CONFIG_HOME`); state is in `~/.local/state/tuios`. tuios is his
  multiplexer (adopted 2026-10-10) and its config is tracked; because tuios
  writes UI state back into `config.toml`, expect small diffs there.
