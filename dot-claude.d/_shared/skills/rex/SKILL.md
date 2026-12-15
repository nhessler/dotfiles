---
name: rex
description: Working inside Nathan's Rex terminal (Superlogical's terminal and multiplexer in one app) — opening and driving panes, reading pane output, Rex's CLI and API. Loads Rex's own version-matched guide (`rex skill show`) and adds Nathan's setup and the gotchas found so far. Running jobs (tests, servers, builds) and messaging other agents are seshi's, his layer on top: see the seshi skill.
when_to_use: ONLY in a Rex terminal, that is when $REX_BLOCK is set and $TUIOS_ENV is not, or when the user mentions Rex. There, ALSO whenever you are about to start a server, watcher, test runner or any other long-running process (with the seshi skill, which runs them); they go in a Rex pane Nathan can see, never background Bash. In a tuios pane use the tuios skill instead. If unsure which you're in, run `fish -c _nh_mux`.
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

- **seshi is his layer on top of Rex**: a project's jobs, the layout,
  agent mail. Its skill (seshi) covers them; load it before you run tests,
  a build, a server or any other long-running process, or message another
  agent. This skill is Rex itself: panes, its CLI, reading output.
- **One session per project**, labeled `org › repo` (spaces around U+203A,
  e.g. `nhessler › dotfiles`); anything outside `~/Projects` is its folder
  name (`BuJo`). `nh open [project]` finds or creates the session and
  switches the app to it. Use that rather than `rex new` with a name you
  made up.
- **One tab per session.** All of a project's panes (agent, server, tests)
  are tiled together in the session's one tab. The guide's recipes open new
  tabs (`rex window new`, `rex run`); here, split instead (`seshi run`
  opens a job's pane for you): `rex split -b "$REX_BLOCK" --focus=false --cwd "$PWD"`.
- **Rex can't minimize tiled panes yet**, so a pane you open stays visible.
  That's the point; don't zoom or float it out of the way unless asked.
- **Pane labels come from seshi**: a job's pane is labeled with the job's
  name, and the project's `.seshi/layout` can name panes. Don't label panes
  yourself (the seshi skill has the rest). The CLI targets a label:
  `rex capture -b test`. An unlabeled pane reports the label `shell`.

## Long-running processes go where Nathan can see them

Servers, watchers, test runners and builds run in a labeled pane, **typed
into its shell** so the shell outlives the process and Nathan can rerun or
take it over. Never start them as the pane's own program (`--keep-open`,
`rex run -- cmd`), and never as background Bash. They're the project's
jobs: `seshi run NAME` runs one (the seshi skill). The panes run **fish**:
write fish syntax (`$status`, not `$?`).

Reading a pane's output is Rex's: `rex capture -b NAME --trim | tail -40`.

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
- **Never type into another agent's pane** (`rex send`). Ask it with
  `seshi mail` (the seshi skill), or tell Nathan.
- **A focused floating pane hands focus to a pane of Rex's choosing when it
  closes**, often the session's last pane, not the one focused before it
  opened. A script that opens a float and lets it close should focus the
  old pane again first.
- **Never kill a session or close panes Nathan may still want** without
  asking. Close the panes and sessions you opened when you're done.
- **Lua in this build lags the docs.** No `rex.block()` handles (use
  `rex.block.call` with `block_id`); terminals take `write`, not `input`;
  `program_status_changed` reaches a script with only `block_id`, so read
  the records with `program_status`; `rex.call` doesn't fill in the session
  (`rex.session.*` does). A block call to another session needs its
  `session_id` as well as its `block_id`, and `session.attach_all` first;
  without the session it goes to the script's own. A script that makes a
  pane and also polls it sees it frozen until the script ends: poll from a
  separate script.
- **Theme, font and other look settings live in the app**, not `init.lua`.
  `dot-config/rex/README.md` has the `rex do` checklist.
- Config lives in `dot-config/rex/` in the dotfiles repo (`~/.config/rex`).
  Rex doesn't watch `init.lua`: `rex config check`, then `rex config reload`.
