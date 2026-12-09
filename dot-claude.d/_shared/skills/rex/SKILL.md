---
name: rex
description: Working inside Nathan's Rex terminal (Superlogical's terminal and multiplexer in one app) — opening and driving panes, starting servers, tests and other long-running processes where Nathan can see them, reading pane output. Loads Rex's own version-matched guide (`rex skill show`) and adds Nathan's conventions and the gotchas found so far.
when_to_use: ONLY in a Rex terminal, that is when $REX_BLOCK is set and $TUIOS_ENV is not, or when the user mentions Rex. There, ALSO whenever you are about to start a server, watcher, test runner or any other long-running process; they go in a Rex pane Nathan can see, never background Bash. In a tuios pane use the tuios skill instead. If unsure which you're in, run `fish -c _nh_mux`.
---

# Rex

## First: load the real guide

Rex ships its agent guide inside the `rex` binary, so it always matches the
installed version. Read it before driving Rex; don't work from memory:

```sh
rex skill show          # the guide: targets, common requests, apps, hosts
rex help <command>      # exact flags for one command in this build
rex api list            # server methods; `rex api describe METHOD` for one
```

You are in Rex when `REX_BLOCK` is set; it is your own pane. Where this file
and the guide disagree, this file wins: it records how Nathan works.

## Nathan's setup

- **One session per project**, labeled `org › repo` (spaces around U+203A,
  e.g. `nhessler › dotfiles`); anything outside `~/Projects` is its folder
  name (`BuJo`). `nh open [project]` finds or creates the session and
  switches the app to it. Use that rather than `rex new` with a name you
  made up.
- **One tab per session.** All of a project's panes (agent, server, tests)
  are tiled together in the session's one tab. The guide's recipes open new
  tabs (`rex window new`, `rex run`); here, split instead:
  `rex split -b "$REX_BLOCK" --label tests --focus=false --cwd "$PWD"`.
- **Rex can't minimize tiled panes yet**, so a pane you open stays visible.
  That's the point; don't zoom or float it out of the way unless asked.

## Pane labels: name the job, not the pane

- A pane gets a label **only while it has a standing job**, from one fixed
  vocabulary used in every project: `server`, `tests`, `build` (and `logs`
  if needed). Rex shows the label in the pane header and the tab, and the
  CLI targets it: `rex send -b tests …`, `rex capture -b tests`.
- **A labeled pane does only its job.** Never borrow `tests` for a build or
  chain a second job onto its command line.
- **Unlabeled panes are for one-off commands** (a migration, `mix
  deps.get`). Use the session's unlabeled shell pane; open one only if
  there's none.
- Agent panes name themselves: Claude sets the terminal title
  (`dotfiles - CC [nh]`). Don't label them.
- No category prefixes (`srv:`, `run:`).

## Long-running processes go where Nathan can see them

Servers, watchers and test runners run in their labeled pane, **typed into
its shell** so the shell outlives the process and Nathan can rerun or take
it over. Never start them as the pane's own program (`--keep-open`,
`rex run -- cmd`), and never as background Bash. The panes run **fish**:
write fish syntax (`$status`, not `$?`).

```sh
rex split -b "$REX_BLOCK" --label server --focus=false --cwd "$PWD"  # once
rex send -b server 'mix phx.server'; rex send-key -b server enter
```

This build has no `rex send --submit`; it arrives with a newer server.

### Waiting for one command: no native signal yet

Rex can wait for a pane's whole program to exit (`rex wait`), not for one
command typed into its shell. Until it can, end the command with a marker
that carries the exit status, and poll the pane for it:

```sh
rex send -b tests 'mix test; printf "nh-done-%s %s\n" 4821 $status'
rex send-key -b tests enter
rex capture -b tests --trim | grep 'nh-done-4821 '   # poll until it appears
```

- **Use a fresh number each run.** The capture includes scrollback, so a
  marker from an earlier run would match at once.
- **Split the marker with `%s`**, as above. The typed command line is in the
  capture too, and must not contain the text you poll for.
- The number after the marker is the command's exit status.

## Gotchas found so far

- **`rex` is only on PATH inside Rex terminals.** `config.fish` puts the
  server's own copy (`$REX_BIN_DIR`) first; `/opt/homebrew/bin/rex` is a
  different build.
- **Clearing a label doesn't restore the old one.** `rex block rename B ""`
  leaves `Block 89abcdef`, not `shell`. When a job ends, rename it back to
  what it was, or close the pane if you opened it.
- **A block in another session needs `-s`.** `rex block rename -s SESSION
  BLOCK …`; a bare full block ID from another session reports "not found".
- **App actions need Remote Control (on) and a client.** `rex client ls`
  lists the app (`matcha` on this Mac); pass `-C matcha` to `rex do`
  `client.*` and `session.select`.
- **App actions that take a file need a full path.** The app can't see your
  directory: pass `"$PWD/…"`.
- **No agent mail.** Rex can't message another agent (no `tuios ask-agent`
  equivalent). Don't type into another agent's pane; tell Nathan instead.
- **Never kill a session or close panes Nathan may still want** without
  asking. Close the panes and sessions you opened when you're done.
- **Theme, font and other look settings live in the app**, not `init.lua`.
  `dot-config/rex/README.md` has the `rex do` checklist.
- Config lives in `dot-config/rex/` in the dotfiles repo (`~/.config/rex`).
  Rex doesn't watch `init.lua`: `rex config check`, then `rex config reload`.
