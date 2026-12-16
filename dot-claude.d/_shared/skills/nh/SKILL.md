---
name: nh
description: Nathan's personal CLI helper (nh command) for dotfiles management — subcommands for rig (machine setup/defaults/fonts), deps (status/outdated/update/track/mark), ssh (load), claude, caddy, projects (list/open — `nh open` opens a project's Rex or tuios session), wave, and secrets.
when_to_use: when the user mentions nh, dotfiles management, SSH key issues, outdated packages, upgrading packages, project listing, or system setup. ALSO when the user asks how to store a secret, credential, API key, token, or environment variable in fish/shell — steer them to `nh secrets` and NEVER recommend `set -U`/`set -Ux` for a secret (fish_variables is tracked in git).
---

# nh — Personal CLI Helper

`nh` is a Fish shell command with subcommands for managing the dotfiles system.

## Design Language

`nh` is an umbrella **namespace**, not one unified CLI — `nh caddy` and `nh claude`
are effectively different tools sharing a prefix, and their *domain* verbs are free
to differ (`map`, `leds`, `reload`).

What stays consistent is the **chrome** — what gets typed reflexively in every group:

- `list` (alias `ls`), `remove` (alias `rm`), `add`, `help`/`-h`/`--help`
- `add` means "make this thing exist in the system"; `remove` is its inverse.
  Verb pairs must be symmetric — that's why `add`/`remove` beat `set`/`remove`
  (a `set` would need `unset`, breaking chrome shared with `nh caddy`).
- Grammar is **command + action** (`nh caddy add`), never action + command.
  An action is either **active** (writes or mutates: `add`, `remove`, `mark`,
  `update`, `reload`, `setup`) or **passive** (reads or reports: `list`,
  `status`, `outdated`, `skipped`, `path`, `current`). Prefer verbs, but do
  not force one — `status` and `outdated` are perfectly good actions.
  **Active is the default reading**, which is why a passive-sounding word must
  never perform a write: `nh deps checked <cat>` was rejected in favour of
  `nh deps mark --checked` precisely because it reads passive while mutating.
- Prefer pairing an active action with a passive one that can inspect its
  effect — `mark` writes the timestamps, `status` reads them.

**Bare-noun rule:** `nh <noun>` with no verb runs the obvious dominant verb where
one exists, and prints help where none does. Today `nh claude` → `continue` and
`nh projects` → `list`; every other group prints help.

**Help convention:** bare `help` is a *verb*, so it works only where verbs live —
at the group level (`nh caddy help`, `nh rig help`). At the action level there are
no verbs left, only flags, so help is `-h`/`--help` (`nh rig setup --help`).
`nh rig setup help` is an **error** that points at `--help`, never a help request.

Corollary that bit once: an action must **validate its arguments** rather than
forwarding them blindly. `bin/setup.sh` ignores unrecognised args, so `nh rig
setup help` used to provision the entire machine. Actions now reject anything
they don't explicitly accept.

**Landed 2026-08-25:** `nh setup` → `nh rig setup`, alongside `rig defaults` and
`rig fonts` (named `rig` because it must cover Linux later, and `host` collides
with Caddy vocabulary).

`nh outdated`/`update`/`sync` → `nh deps outdated`/`update`/`track` — `track`
rather than `sync` because the Brewfile is a curated reinstall list, not a mirror;
`sync`'s `keep|remove|skipped|reset` sub-verbs moved under it intact (which is also
why the group verb couldn't just be `keep` — that name was taken one level down).
`nh update` and `nh outdated` stay as documented top-level aliases.

**Top-level alias rule:** grammar stays noun + verb, but a verb used constantly
may also get a top-level shortcut (`docker ps` beside `docker container ls`).
Today: `nh outdated`, `nh update` (→ `nh deps …`) and `nh open` (→ `nh projects
open`, added 2026-10-07). The grouped form is the canonical one in help and
docs; the alias is a convenience, never the only way in.

**Open (taps and trust).** `track` has no tap category, so taps get no curation
loop. But note the Brewfile is *correct* today — verified 2026-09-02: six
third-party taps exist locally, and only the two the Brewfile declares
(`d12frosted/emacs-plus`, `gigalixir/brew`) have any installed formula. The other
four are orphans from abandoned experiments. An earlier note here claimed four
taps would be "lost" on a fresh rig; that was wrong.

The live breakage is Homebrew 6's tap-trust gate, which stops `setup.sh` with
`Refusing to load formula ... from untrusted tap gigalixir/brew`. Trust lives at
`$XDG_CONFIG_HOME/homebrew/trust.json`, else `~/.homebrew/trust.json` — and
because `setup.sh:123` exports XDG_CONFIG_HOME while the interactive shell does
not, **the two read different files**. Verified 2026-09-02: interactive brew
reports `taps: ["d12frosted/emacs-plus"]`, the same command with XDG_CONFIG_HOME
set reports `taps: []`. So trusting a tap by hand does not fix `nh rig setup`.

Decided but NOT landed: set `XDG_CONFIG_HOME` in `config.fish` (a no-op for tools
already defaulting to ~/.config, and it puts trust.json inside this repo since
~/.config symlinks here); commit `trust.json`; gitignore `trust.json.lock`;
untrack the stale 2023 `Brewfile.lock.json`, which Homebrew never installs from.

## Subcommands

### nh rig
Configures this machine as a whole. Subcommands: `setup [--skip-mas]` (runs `bin/setup.sh`), `defaults` (runs `bin/macos-defaults.sh`), `fonts` (runs `bin/install-nerd-fonts.sh`). `setup` runs everything — `defaults` and `fonts` are its phases 4 and 5 — so the individual commands exist for re-running just one part.

**`setup.sh` is idempotent** (verified 2026-08-25): `brew bundle upgrade`, asdf plugin/version installs behind existence checks, a `$SHELL` check before `chsh`, and `defaults write` calls. It converges rather than no-ops, so re-running also pulls newer upstream versions — it is *not* a once-per-machine command.

Named `rig` because it has to cover Linux eventually (`mac` too narrow, `sys`/`machine` rejected, `host` collides with Caddy vocabulary). Moved from top-level `nh setup` on 2026-08-25; that form still works but prints a pointer. `nh rig defaults` refuses to run on non-Darwin. Note `bin/setup.sh` itself still hard-aborts on non-Darwin — making it cross-platform is future work.

### nh deps
Dependency management across Homebrew, ASDF, Mac App Store, macOS and Emacs. Subcommands: `status`, `outdated`, `update`, `track`, `mark`. Bare `nh deps` prints help.

**`nh outdated` and `nh update` remain supported top-level aliases** — the two highest-frequency commands in `nh`, where the shortcut is worth the redundancy (the call Docker made keeping `docker ps` alongside `docker container ls`). They are not deprecated. `nh sync` *is* retired: it forwards to `nh deps track` with a pointer.

Implementations still live in `_nh_outdated.fish`, `_nh_update.fish` and `_nh_sync.fish`; `_nh_deps.fish` is only a dispatcher. `_nh_sync` kept its name deliberately — renaming it would churn 27 private `_nh_sync_*` helpers for no user-visible gain.

#### nh deps outdated
Checks for outdated dependencies across: Homebrew, ASDF, Mac App Store, macOS, and Emacs packages. Each category shows two timestamps: last checked and last upgraded. Each `_nh_outdated_*` function calls `_nh_set_last_checked` after running. macOS check actually runs `softwareupdate -l` (slow but accurate) — `-o/--only <cat>` runs a single category and is the way to skip it. Note `track` uses a different, finer-grained vocabulary for its own `--only` (brew and cask are separate there), so the two flags do not share a category list.

#### nh deps update
Updates packages across the system:
- `brew update && brew upgrade`
- `mas upgrade` (Mac App Store)
- Sets ASDF globals to latest installed versions
- Emacs `package-upgrade-all` in batch mode
- macOS: reminder only (not auto-upgraded due to potential restarts; use `nh deps mark --upgraded macos` after applying manually)

Each section calls `_nh_set_last_upgraded` to track upgrade timestamps separately from check timestamps.

`-o/--only <cat>` runs a single category. Supporting that meant splitting the body into per-category `_nh_update_*` functions; the main loop then iterates `_nh_deps_categories` like `status` and `outdated` do.

#### nh deps track
Interactive reconciliation of installed vs tracked packages, with `keep` (default) / `remove` / `skipped` / `reset` sub-verbs and `-o/--only <cat>`. Categories: brew, cask, mas, asdf, emacs — **note there is no tap category**, so third-party taps are tracked nowhere and would be missing on a fresh rig. **See `references/track.md` for detailed usage.**

#### nh deps status
Passive counterpart to `mark`: prints when each category was last checked and last upgraded, running nothing.

```
nh deps status [-o|--only <category>]
```

The same information appears in `nh deps outdated` headers, but only as a side effect of running all five checks including the slow `softwareupdate -l`. `status` makes "when did I last look at this?" answerable instantly. Reads `~/.local/state/nh/outdated-checks` and `upgrade-runs`; writes nothing.

Category names, labels **and order** come from `_nh_deps_categories.fish`, the single source of truth: `mark` validates against it, and `status`, `outdated` and `update` all iterate it, so the three present categories identically. **macOS is deliberately last** — it is the slowest check in `outdated` (`softwareupdate -l`) and a manual-action reminder in `update`, so it belongs at the end of both. `-o/--only` is available on all three; `track` is the odd one out, with its own finer-grained vocabulary. It emits `key<TAB>Label` pairs from one function deliberately — splitting the label lookup into a sibling helper would be an autoload hazard, since fish resolves functions by filename.

#### nh deps mark
Stamps the timestamps `outdated` displays, without running a check or an upgrade.

```
nh deps mark (--checked | --upgraded) [--all | <category>...]
```

At least one of `--checked`/`--upgraded` is **required** and both may be combined; either `--all` or one-or-more categories is required. Bare `nh deps mark` prints usage and exits **1** (invalid invocation); `--help` prints the same usage and exits **0**.

Two design points worth keeping:
- It sits at the `deps` level, not under `outdated`, because `outdated` *displays* these timestamps while `mark` *writes* them — nesting the writer under the reader was the original mistake.
- **No silent default.** The old `nh outdated mark <cat>` quietly meant "checked", which is precisely how `_nh_update` came to advertise `Mark as upgraded after applying: nh outdated mark macos` — an instruction that never stamped `upgraded` at all. Requiring an explicit flag makes that class of bug unwritable.

`nh outdated mark <cat>` and `mark all` still work: they print a pointer and translate to `--checked` (their historical meaning). Lives in its own `_nh_deps_mark.fish` because `_nh_outdated` calls it and fish autoloads by filename — bundling it in `_nh_deps.fish` would leave it undefined when reached via the top-level `nh outdated` alias.

#### State Files
- `~/.local/state/nh/outdated-checks` — last check timestamp per category
- `~/.local/state/nh/upgrade-runs` — last upgrade timestamp per category

### nh ssh
SSH keys and hosts. (Replaced `nh add-keys`, which is gone.)
- `nh ssh load [--dry-run]` — loads `~/.ssh`'s private keys into the agent, passphrases in the macOS keychain.

**Suggest `nh ssh load` when the user hits SSH authentication failures with git or GitHub** (keys not in the agent after a reboot). For a push that works when it shouldn't, check `IdentitiesOnly yes` (see `docs/ssh-setup.md`). Key naming and config layout: `docs/ssh-setup.md`.

### nh claude
Opens Claude Code in the current directory with a named Ghostty tab. Auto-routes to the right account based on cwd. Subcommands: `new`, `continue` (default), `current`, `register`, `unregister`, `map`, `unmap`, `list`. A `claude.fish` wrapper also cwd-routes the **bare `claude`** command (so `claude mcp add` etc. hit the right account without `nh`). Inside **tuios**, both paths name the window `<folder> - CC [<account>]` while claude runs (so the session rail shows the project, not "claude") and clear it on exit; outside tuios that's a no-op. Both also refresh the generated GitButler skill at `~/.local/state/nh/skills/gitbutler` when the `but` binary is newer than it; that copy is read through the gated `gitbutler` shared skill, never linked as a skill itself (its own description claims all git work). **See `references/claude.md` for detailed usage including the multi-account migration, the bare-`claude` wrapper, and the isolation model.**

### nh caddy
Manages per-project `Caddyfile.local` imports against a master Caddyfile. Subcommands: `add` (links a project's `Caddyfile.local` into the master, generating one from a template if absent; `--force` regenerates), `remove`, `list`, `reload`. **See `references/caddy.md` for detailed usage.**

### nh projects
Lists projects under `~/Projects/<org>/<name>` as `<org>/<name>`, **plus** registered projects that live outside that tree (read from `~/.local/state/nh/projects` — e.g. an Obsidian vault under `~/Library`), printed as a bare `<name>`. Bare `nh projects` runs `list`. `-o/--org <org>` scopes to one org and prints just `<name>`; `--no-org` shows only the registered externals; `--paths` adds the full filesystem path (tab-separated). `--org` and `--no-org` are mutually exclusive.

**`nh projects open [project]`** (alias **`nh open`**) opens a project's session, creating it if needed: with no project, the one the current folder is in, else an fzf picker (open sessions, then every project). It picks the multiplexer from the environment: **inside Rex** it creates or finds the Rex session and switches the app to it (`session.select`, which needs Remote Control on in Rex's settings); **inside tuios** it switches the current window; **anywhere else** it starts tuios, since Rex can't run inside another terminal. Session names are `org › repo` (U+203A with spaces — `:` and `/` break tuios) for `~/Projects`, the registered name otherwise. The engine **inside Rex** is seshi's `~/.config/seshi/open` (bash, sharing `sessions.sh` with Rex's `leader s` picker; it only calls `seshi pick`, which lists, makes and switches sessions). **Elsewhere** it's **tsesh** in `~/.config/tsesh/` (bash; tuios 0.9.0's `switch-session --create --cwd` and `new --cwd`), which also backs tuios's `leader s` picker and `leader l` last-session keys, borrows seshi's `sessions.sh` for the project list and the picker's look, and goes when tuios does. Both read the same project sources directly (folder scan + registry) for speed; `open` errors cleanly if its engine is missing.

The bare org positional (`nh projects nhessler`) was **retired 2026-08-25** — a positional that silently changed the output shape meant re-reading the help to know which form you were in. It now errors with a pointer to `--org`. Note `nh caddy` completions feed off `nh projects`, so externals became tab-completable there as a side effect.

### nh secrets
Manages machine-local fish **environment secrets** (API keys, tokens). Subcommands: `add NAME [VALUE]` (prompts silently if VALUE omitted, so it never hits shell history), `list` (names only — never values), `remove NAME` (alias `rm`), `edit` (opens `$EDITOR`, then re-sources into the current shell), `reload` (re-source the file into the current shell — for values added/changed in another tab), `path`.

`add`/`remove` already update the current shell (`set -gx`/`set -e`) and future shells (the conf.d loader). `reload`/`edit` re-source on demand; note re-sourcing applies adds/changes but can't unset entries removed elsewhere (those clear on a new shell). Cross-shell live propagation is intentionally not done — that would mean `set -U` (tracked) or per-prompt polling.

**The rule this exists to enforce:** never store a secret with `set -U`/`set -Ux`. `dot-config/fish/fish_variables` (fish's universal-variable store) **is tracked in git**, so a `set -Ux` secret gets committed and pushed. Instead:
- Secret **values** live outside the git tree at `~/.local/state/nh/secrets.fish` (`chmod 600`), written as `set -gx NAME '...'`.
- `dot-config/fish/conf.d/load-local-state.fish` (tracked, secret-free) sources `~/.local/state/nh/*.fish` early — before `config.fish` — so exports are available for the rest of startup.
- `nh secrets add` also applies the value to the current shell immediately.

Scope note: this is for **fish environment secrets only**, not project `.env`/private-key files (a separate credential guard is planned).

A `secrets-guard.sh` PreToolUse hook blocks Claude from reading `secrets.fish` or running `nh secrets add|remove|edit|get`; `nh secrets list`/`path` stay allowed. So when helping the user, **do not** try to read the secrets file or add secrets yourself — tell the user to run `nh secrets add`.

### nh wave
Elgato Wave XLR / Wave Link helpers. Subcommands:

- **`nh wave leds [--show]`** — sets the Wave XLR LED indicator colors to the Monokai palette (general = blue `#66D9EF`, mute = pink `#F92672`, gain reduction = orange `#FD971F`) by patching Wave Link 3's `config.json` and restarting Wave Link so the colors reach the hardware. `--show` prints current colors without changing anything. Run it whenever the ring resets to default (a known Wave Link 3.x persistence bug: colors live in the config but only reach the device on app launch, and Wave Link rewrites the file on exit — so the command quits the app, patches while closed, then relaunches). Timestamped backups land in `~/.local/state/nh/wave-leds/`. The app must be **"Elgato Wave Link"** (`open -a "Elgato Wave Link"`), not `/Applications/Wave.app`.
- **`nh wave fix`** (alias `reinstall`) — `brew reinstall elgato-wave-link`. The cask is `auto_updates`, so the app self-updates and occasionally removes itself without cleanly reinstalling; this restores it. Settings/LED colors are preserved (they live in Application Support, not the `.app`).

## Key Files
- `dot-config/fish/functions/nh.fish` — main dispatcher
- `dot-config/fish/functions/_nh_*.fish` — subcommand implementations
- `dot-config/fish/completions/nh.fish` — tab completions
- `dot-config/fish/conf.d/load-local-state.fish` — sources `~/.local/state/nh/*.fish` (incl. `secrets.fish`) early
- `dot-claude.d/_shared/hooks/secrets-guard.sh` — PreToolUse hook keeping Claude out of the secrets file
- `dot-config/homebrew/Brewfile` — tracked Homebrew packages
- `dot-config/asdf/plugins` — tracked ASDF plugins
- `bin/setup.sh` — machine setup script
- `bin/install-nerd-fonts.sh` — installs all nerd fonts via Homebrew

## Adding New Subcommands
1. Create `dot-config/fish/functions/_nh_<name>.fish`
2. Add `case <name>` to the switch in `nh.fish`
3. Add help text to `_nh_help`
4. Update `dot-config/fish/completions/nh.fish`

## ASDF Version Comparison
When comparing ASDF versions, strip `-otp-*` suffixes before comparing (e.g., `1.19.5-otp-28` matches `1.19.5`). Use `string replace -r -- '-otp-.*' ''` (the `--` is required to prevent Fish from interpreting `-otp` as a flag).

## ASDF Plugin Updates
`asdf plugin update --all` hangs in ASDF 0.18.x. Update plugins individually in a loop instead.
