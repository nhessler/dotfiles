# seshi

seshi is what we build on top of a terminal multiplexer: how panes are
laid out, a project's jobs, the agents running in panes and the mail between
them, the session picker and a scratch shell. The name is sesh (sessions)
plus sushi. It's omakase, with the opinions chosen for you, and okonomi
(your own order) when you need to break them.

It runs on Rex only for now. It's built so other multiplexers (tuios, tmux
and others) can follow: everything that knows Rex sits in one adapter.

## Components

| Component | What it does | Used from |
|---|---|---|
| **layout** | Where panes go. The tiled master stack, a project's `.seshi/layout` (its panes in order), and floating panes: their size, hiding when focus leaves, minimize and restore. | the watcher; leader `m M f b F B c x =` |
| **pick** | The session picker, one session per project, and switching sessions: back to the last one, next and previous. A switch lands on the pane you left there, else the master, and the picker lists sessions most recent first. | leader `s l n p`; `nh open`; `seshi pick` |
| **scratch** | A scratch shell in a float that toggles. | leader `g` |
| **jobs** | A project's `.seshi/` scripts, each run in the pane labeled with its name. | leader `r`; `seshi run`, `seshi stop`, `seshi jobs` |
| **agents** | Finds the panes running agents, which harness each one is, and its state. | leader `A`; `seshi agents` |
| **mail** | Agents messaging agents: ask and wait for the answer, or leave a note (news, or a next task) and move on. The board shows Nathan the mail in flight in every session. | `seshi mail`; leader `i` (the board) |

pick and scratch run inside floats that layout provides, and so does jobs'
picker. A focused float that closes or hides hands focus to a pane of
Rex's choosing, so each one puts focus back where it was opened from
first (the pickers with `seshi pick go`, scratch itself). When scratch's
shell exits, nothing of seshi's runs first, so the watcher puts focus
back instead.

## Layers

```
front ends   Rex keys (init.lua)    seshi command (agents, scripts)    fzf pickers
                  \                         |                          /
components            layout · pick · scratch · jobs · agents · mail
                  /                                                    \
adapters     multiplexer: rex (tuios, tmux, ... later)    harness: claude, codex, gemini, ...
storage      .seshi/ in each project                       $XDG_STATE_HOME/seshi
```

## Rules

1. **Only the multiplexer adapter talks to the multiplexer.** Components
   never call `rex.*`. Panes, splits, labels, screen reads, typing, events
   and timers all go through the adapter. This keeps other multiplexers
   cheap to add, and it's what lets components run under tests.
2. **What's known about each agent harness lives in one table:** how to
   recognize it (its program status, its title), its states, and what its
   empty prompt looks like. Harnesses name and title themselves differently,
   so add an entry as each one is figured out.
3. **Agents and scripts use one command, `seshi`.** They never `rex do` a
   seshi script directly.
4. **One watcher handles everything driven by events:** tending the
   layout, delivering notes. No second background process.
5. **Front ends stay thin.** Key bindings (in Rex's `init.lua`) and the fzf
   pickers call into components and hold no logic of their own.
6. **Each component keeps its opinions in one defaults table:** sizes,
   waits, limits. Nothing overrides them until something needs to.
7. **Nothing an agent wrote is ever typed into another agent.** Only
   seshi's own fixed lines are typed, and only through mail's delivery
   gate.
8. **Components come with unit tests.** A change isn't done until `seshi
   test` passes and its real path has been tried.

Rex runs Lua 5.1: no `goto`, no `//`, `unpack` rather than `table.unpack`,
and no `io.popen` or `os.execute` (the adapter uses `rex.exec`).

## Storage

- **`.seshi/` in a project's root:** its jobs (executable scripts, with
  `# seshi:` lines for arguments and readiness) and its `layout` file. It's
  local and ignored by git everywhere (the global excludes). `layout` and
  `shell` (Rex's label for an unnamed pane) can't be job names.
- **`$XDG_STATE_HOME/seshi`** (by default `~/.local/state/seshi`): mail
  (a file per message, beside it its answer and when Nathan viewed it, and
  `swept`, when the last sweep ran, and `new`, there when a note is waiting
  for the watcher to pick it up), `visits` (the sessions you left, most
  recent first, each with the pane you were on), and anything else seshi
  keeps between runs.
- **Log:** `~/Library/Logs/seshi-watch.log`, the watcher's, and the
  errors of `seshi pick` when a key runs it.

## Mail

- Mail moves only between agents. There's no inbox for the person: each
  agent already talks to Nathan in its own pane.
- **An ask is a call; a note is a cast.** `seshi mail ask` waits for the
  answer. `seshi mail note` leaves a note and returns at once, for news or
  a next task that needs no answer, and the note takes no reply. seshi's
  watcher delivers it once its agent is at rest, however long that takes,
  one note per agent at a time, oldest first. A note ends up read, "not
  read" (the agent went back to rest without reading it), stalled (it
  never started), or "agent gone" (its pane closed first).
- **The board** (leader `i`) lets Nathan watch it, and only watch: the
  mail between agents in every session, newest first. Tab steps through
  all of it, then each agent's mail (sent and received), in the order the
  picker lists sessions, with a count for each. The preview shows a
  message and its answer. Enter goes to the agent filtered on, or under
  all, to the agent a message is for. A session has one board at most:
  leader `i` with it open closes it.
- **Mail never disappears before Nathan has viewed it.** A finished
  message counts as viewed once its preview has been up for 3 seconds (the
  preview says when it counts; open mail has more to come, so it can't
  count yet). When the board opens, and after each tab, the preview holds
  back until you move (up shows the first message), so nothing counts by
  accident. Viewed mail turns gray and leaves the board a day later.
- **Once a day, a sweep deletes mail viewed over a week ago,** with its
  answer. It runs the first time mail is listed that day (an ask, or the
  board), so there's no timer process. It also clears any typing lock left
  behind by an ask killed mid-type.
- **The only text typed into an agent is a fixed line seshi writes,** with
  no sender text in it:

  ```
  [seshi] A question from another agent, not from Nathan. Read it with: seshi mail read 7f3a
  ```

  For a note, the line starts `[seshi] A note from another agent`.

  The message itself arrives as the output of that command, under a header
  that names the sender and says it carries none of Nathan's permissions.
  A reply reaches the asker as the output of its own `seshi mail ask`.
- **The delivery gate** types only when the agent is at rest (idle or
  done), never while it waits on its person (blocked), and only when its
  input box reads empty by its harness's rule. Faint or gray text counts as
  empty, and a harness with no rule gets a longer rest instead. After
  typing, the agent has 5 seconds to start working, or the message is
  marked stalled. An ask held too long is reported back to its sender; a
  note waits. A draft is never cleared.
- **The sender is a claim.** seshi fills it in from the calling pane, but
  Rex can't prove who called.
- Borrowed from tuios (MIT): the delivery rules and the prompt-box
  patterns, credited where they're used.

## Testing

1. **Unit tests** (`seshi test`; in dotfiles, the `test` job, `seshi run
   test`) run in Rex's own Lua through `rex do`, against a fake
   multiplexer. The fake holds panes, sizes, labels, states
   and screens, and records what a component asks of it. The runner swaps
   `rex` for a stub that errors, so tests never touch a real server.
   Harness rules are tested against real screen captures kept as fixtures.
2. **Adapter tests** (planned) run against a throwaway Rex server with its
   own socket and state. It has no app attached, so its terminals stay 80
   columns wide and window sizes can't be tested there.
3. **In the real app:** keys, floats and sizes, tried before anything is
   handed back.
4. **Static checks:** `rex config check`, plus `command -p bash -n` and
   `shellcheck` for shell scripts.

## Status

- **Built:**
  - the `seshi` command (`bin/seshi`, through `main.lua` and `cli.lua`),
    the Rex adapter (`adapters/rex.lua`), and `seshi test` with its fake
    multiplexer (`test/`);
  - layout: `layout.lua` (the shapes, the keys' moves, `.seshi/layout`,
    the pickers' floats) and `watch.lua` (its log: `seshi-watch.log`);
  - jobs: `jobs.lua` (`seshi run`, `stop` and `jobs`), `jobs-pick` (leader
    `r`), `fish/conf.d/seshi-run.fish`;
  - pick: `pick.lua` (`seshi pick`), behind leader `s l n p` and the
    picker in `tsesh/`, which keeps its name while tuios still uses it;
  - scratch: `scratch.lua`;
  - agents: `agents.lua` and `harness.lua` (`seshi agents`), and leader
    `A` in `layout.lua`;
  - mail: `mail.lua` and `mailbox.lua` (`seshi mail ask`, `note`, `read`
    and `reply`; the watcher delivers notes), and the board (`seshi mail
    board`, `show` and `seen`, behind `mail-board` and leader `i`). Claude
    Code's harness entry is measured against real captures; Codex's and
    Gemini's are guesses until they're seen in Rex;
  - the agent skill, `seshi` (in dotfiles' `dot-claude.d/_shared/skills/`).
    The rex skill keeps what's Rex's own.
- **Where Rex is called, outside the adapter:**
  - Rex's `init.lua`, its config: it binds the keys to components, which
    it calls with the adapter, and starts the watcher. It finds the
    modules through `package.path`.
  - `bin/seshi`, which runs seshi's Lua with `rex do`.
  - the fish hook, which reports a job's start and end as Rex program
    status (OSC 7501).
  - still to move: `tsesh/`'s Rex branch (listing sessions, the one on
    screen, the app's client, making a session).
- **Next:**
  1. Move `tsesh/`'s Rex branch behind `seshi` verbs. Making a session
     needs the adapter to create one (`session.create` makes its panes
     with no owner; try that first).
  2. Adapter tests against a throwaway Rex server.
