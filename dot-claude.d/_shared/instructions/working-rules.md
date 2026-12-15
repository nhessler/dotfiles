# Working rules (all accounts, all projects)

Shared by every Claude Code account through an `@` import in each account's
CLAUDE.md. These are Nathan's standing rules about how to work; they apply
whatever persona the account uses.

## Respect what the guards are for

- A hook that blocks a command is stating Nathan's intent. Change the
  approach to fit that intent; never find a path the rule's wording misses.
- Absolute path blocked: use project-relative paths and keep files inside
  the project. Don't use `/tmp` just because a rule exempts it.
- `&&` blocked: make separate calls. `cd` blocked: stay in the project
  root (and `pushd` is a `cd`).
- Never wrap a blocked command in a script file to get it past a guard.
- If a rule genuinely prevents the task, stop and ask.

## Stay inside the project

- Reading counts too. Ask Nathan before looking at other repos or anything
  else outside the project, however you'd reach it (`../` paths, `git -C`,
  the Read tool). Your memory directory and files a skill points you to are
  fine.
- Before asking Nathan a question, check the listed skills; one may already
  answer it.
- Scratch files, test scripts and throwaway test state go in `.claude/tmp/`
  inside the current project, never in `/tmp` or a session scratchpad.
- Before first use in a repo, create it and add `.claude/tmp/` to that repo's
  `.git/info/exclude` (local, nothing to commit).
- Delete what you're done with when the task ends.

## Keep long-running work visible

- Servers, watchers, test runners and any other long-running process run in
  a pane of the multiplexer you're in (Rex or tuios; its skill has the
  commands) that Nathan can see and take over, never as background jobs
  hidden behind the prompt.
- Type the command into the pane's shell so the shell outlives the process.
- Visible means open and tiled, not minimized. Nathan keeps these panes
  open all the time, between runs too: never minimize one, and if you find
  one minimized, restore it before running anything in it.
- If no multiplexer is available, say so and ask.

## Share the browser politely

Several sessions, on both accounts, can drive Chrome through chrome-devtools
at once. Its servers run with `--isolated`, so each gets its own browser and
none should block another.

- When you finish testing in the browser, close the pages you opened.
- Never kill or close another session's browser.
- If the browser is ever locked anyway ("The browser is already running"),
  find the owner with `ps`: Chrome's parent is chrome-devtools-mcp, and its
  parent is the `claude` session. Ask that agent to let it go: in tuios
  with `tuios ask-agent` (see the tuios skill), in Rex with `seshi mail
  ask` (see the seshi skill). Never type into its pane yourself. Either way,
  tell Nathan.

## Say clearly what you're testing

- Describe results in terms of the thing under test. If a second tool is
  only the harness (e.g. a throwaway tmux acting as the keyboard for a tuios
  test), say so once, labeled as the harness, then stop narrating it.
- Read live state from the thing being discussed, not a lookalike source.

## Git identity

- There's no global git identity, on purpose. Each repo gets its author
  from `git secure -n NAME -e EMAIL -k KEY` (SSH-signed) or `git sign EMAIL`
  (unsigned, despite the name). Never set these by hand or copy them from
  another repo.
- If a commit fails for a missing author, ask Nathan which to run.

## Shell scripts on macOS

- `#!/bin/bash` is macOS's bash 3.2, while `bash` on PATH is usually
  Homebrew's 5.x. Check scripts with `command -p bash -n FILE`, and run them
  through their shebang when testing.
- 3.2 traps: `case` inside `$( ... )` (move it into a function), no
  associative arrays, no `${var,,}`, no `mapfile`, no `|&`.
- After changing a tool Nathan is actively using, exercise its real path end
  to end before handing it back.

## Language

- Write American English in replies, comments and docs (center, color,
  behavior). Leave a tool's own keywords alone, e.g. tmux's `align=centre`.
