---
name: nh-caddy
description: Detailed guide for nh caddy — per-project Caddyfile.local management for local Caddy reverse-proxying.
trigger: when working with nh caddy, local Caddy server setup, .test TLD development, reverse_proxy configuration, per-project Caddyfile.local files, or the master Caddyfile at ~/Projects/nhessler/dotfiles/caddy/Caddyfile
---

# nh caddy — Per-Project Caddyfile.local Management

Manages local Caddy reverse-proxy configuration as a master Caddyfile that
`import`s per-project `Caddyfile.local` files. Each project owns its own site
blocks; the master file is just a thin index of imports.

## Subcommands

```
nh caddy add [project] [--domain D] [--port P] [--static] [--force]
nh caddy remove [project] [--purge]
nh caddy list [project] [--verbose]
nh caddy reload
```

`rm` is an alias for `remove`. `ls` is an alias for `list`.

`add` is one intent — "serve this project" — regardless of starting state.
With no `Caddyfile.local` present it generates one from a template and imports
it; with one already there it imports it untouched and prints "Using existing".
Template flags apply only when generating, and are *warned about* rather than
silently dropped when the file exists. `--force` regenerates over an existing
file (overwrites).

Merged from a former `new`/`add` split (2026-08-24): the two differed only by
whether the file already existed, which is an implementation detail the caller
shouldn't need to know before choosing a verb. `nh caddy new` still forwards to
`add` with a notice. `add` and `remove` are inverses on the import line;
`add` and `remove --purge` are the outer pair (file + import).

## Project Resolution

If `[project]` is omitted, defaults to the current working directory (the
basename becomes the project name).

If a bare name is given, resolution order:
1. Registry file `~/.local/state/nh/projects` (name=path lines)
2. `~/Projects/$name` (direct child, e.g. an org dir)
3. `~/Projects/*/$name` (one level deep — matches `~/Projects/<org>/<name>`)

If ambiguous (multiple `~/Projects/*/$name` matches), errors with a list of
candidates and suggests the explicit `org/name` syntax.

If `<org>/<name>` is given, resolves directly to `~/Projects/<org>/<name>`
with no ambiguity check.

`nh caddy add` auto-registers the resolved (name, path) into the registry, so
later `nh caddy remove <name>` works from any cwd.

**Paths are always canonical (realpath).** Both `_nh_project_resolve` and
`_nh_caddy_target` (cwd branch) resolve symlinks before emitting a path, so
the same project produces byte-identical import lines no matter which door it
enters through (registry, glob, or a symlinked cwd). This matters because
import add/remove match by exact string (`grep -qxF`/`-vxF`). Design call
(2026-07-06): symlinks are plumbing, not interfaces — an import line records
the real path, so re-pointing a symlinked project dir requires a re-add.

**Import lines are always quoted — strict writer, tolerant reader (design
call 2026-07-06).** Caddy tokenizes on whitespace, so spaced paths must be
quoted; rather than quote conditionally, `_nh_caddy_import_line` (the ONLY
constructor for import lines — never build one inline) always emits
`import "<path>"` and rejects paths containing a double-quote or newline.
Readers stay tolerant of hand-written unquoted lines: the add
idempotency check and remove match both forms (`grep -qxF -e quoted -e
unquoted`), and `list` recognizes and unwraps both. The `--static` template
quotes `root * "<path>"` for the same reason. Existing master import lines
were migrated to the quoted form on 2026-07-06.

## Template Modes for `add`

Three template variants, chosen by flags. These apply only when `add` is
generating a `Caddyfile.local` — i.e. none exists, or `--force` was passed:

| Flags | Template |
|-------|----------|
| `--port N` | Active `reverse_proxy localhost:N` |
| `--static` | Active `file_server` rooted at the project dir |
| Neither | Commented examples (both patterns shown, user fills in) |

Domain defaults to `<project>.test`. Override with `--domain <host>`.
Domains containing whitespace are rejected outright (hostnames can't have
spaces — this also catches spaced project names via the derived default;
pass `--domain` explicitly for those).

All templates include `tls internal` for Caddy's local CA.

## Master Caddyfile

Defaults to `~/Projects/nhessler/dotfiles/caddy/Caddyfile`. Override with
the `NH_CADDY_FILE` environment variable (useful for testing).

The directory `caddy/` is gitignored as per-machine config. The user has
set up Caddy (via Homebrew) to load this file — most likely via a symlink
or service config pointing at it. Don't assume how Caddy itself is started;
just trust the master file path.

## `nh caddy list` Output

```
nh caddy list [project] [--verbose|-v]
```

Lists every site in the Caddy config with the ports it sends traffic to —
the imported `Caddyfile.local` files **and** the legacy site blocks written
straight into the master Caddyfile — so a new project can pick a port no
site uses. (2026-10-17: it used to show only imported projects' domains.)

Grouped by where each site is defined: one group per imported project
(named by its folder), alphabetical, then `caddy` last for the master's own
sites. Sites are alphabetical within a group. Each site line lists its
ports in numeric order, then `file` if it serves files (`file_server`), or
`-` for neither. One aligned column across the whole listing:

```
convivial-confs
  build.exmexconf.test   file
  exmexconf.test         3211, 3213, file

caddy
  vane.test              3000
```

- `[project]` filters to one group (`caddy` for the master's sites;
  `org/name` works, matched by folder name). An unknown name errors and
  lists the groups.
- `--verbose` adds each group's Caddyfile path to its header (it absorbed
  the old `--paths`, 2026-10-17) and each site's routes beneath it — every `handle` /
  `handle_path`, by path or `@matcher` (a bare `handle {` shows as `/`) —
  each with its own ports, in the order they open in the file. Ports
  outside any handle stay on the site line. Which route wins is a
  per-project concern (the project has its file), so the default view
  leaves routes out.
- A port that another site block also uses gets `(⚠ also <sites>)`, across
  all groups even when filtered. Domains sharing one block
  (`a.test, b.test {`) aren't a clash.
- A broken import shows `(missing file)` under its project.

Parsing (`_nh_caddy_site_targets`, awk): top-level site blocks only —
the global options block `{` and snippets `(name) {` are skipped; comments
are dropped before brace counting, and placeholders like `{path}` are
balanced on their line so they don't move the depth. Ports come from
`reverse_proxy` lines and `to` lines inside a `reverse_proxy { }` block
(every `:NNNN` on the line). Only the config is read — nothing checks what
is listening right now.

On hold (2026-10-17, his call): port claims per project
(`nh caddy claim/release`, state in `~/.local/state/nh/`), reserved
framework ports, and a way to ask for or check a free port. Don't build
until he picks them up again.

## `nh caddy add`

Handles both starting states. Pre-flight checks run before any writes: the
import line must be serializable, and the master must exist — checked *before*
generating, so a missing master can't strand a freshly written
`Caddyfile.local` behind a failure. Then it generates the file from a template
or leaves an existing one untouched, appends the import line idempotently
(exact-match guard against both quoted and unquoted forms — re-running prints
"Import already present (no change)"), and registers the project.

Existing files are adopted as-is: checked into a repo, hand-written, or left
behind by `nh caddy remove` without `--purge`.

## `nh caddy remove`

Removes the import line from the master Caddyfile via `grep -vxF` (matching
both the canonical quoted form and a hand-written unquoted one) to a temp
file, then atomic `mv`. No regex hazards.

By default, the project's `Caddyfile.local` is kept (might have hand-tuned
content). Pass `--purge` to also delete the file and unregister the project.

## `nh caddy reload`

Wraps `caddy reload --config <master> --address 127.0.0.1:2019`. Uses
Caddy's admin API — graceful, zero downtime. If Caddy isn't running, the
underlying command will error and surface the message naturally.

The explicit `--address 127.0.0.1:2019` is **required** on macOS: Caddy's
admin server binds only to IPv4 by default, but `localhost` resolves to
IPv6 `[::1]` first (because of the `::1 localhost` line in `/etc/hosts`),
so without the flag the reload client gets "dial tcp [::1]:2019: connect:
connection refused".

Important: Caddy does **not** watch the filesystem. After every change to
master or any `Caddyfile.local`, the user must explicitly reload.

If reload fails with "ambiguous site definition", the master Caddyfile and
some imported `Caddyfile.local` are both claiming the same hostname. Caddy
rejects the new config and keeps the previous one running — find both
definitions (grep both files), decide which owns the domain, delete the
other.

If reload fails with "connection refused", check whether Caddy is actually
running (`brew services list`, `pgrep -lf caddy`). Brew installs ship a
launchd plist; `/opt/homebrew/etc/Caddyfile` is symlinked to the master.

## Conventions and Gotchas

- **Filename is `Caddyfile.local`** — matches `caddyfile-mode` Emacs major
  mode for syntax highlighting, distinct from any production `Caddyfile`.
- **`.test` TLD** is the user's convention for local dev. Browsers route it
  to Caddy because of system-level resolution (likely dnsmasq or hosts).
- **`tls internal`** triggers Caddy's local CA — first use will prompt for
  trust; certs persist in `~/Library/Application Support/Caddy/`.
- **Conflicting hostnames fail loud at reload** — Caddy refuses the config
  and keeps the previous one running. You can't accidentally clobber.
- **Globs in `import` are evaluated at load time.** New project added but
  not reloaded yet → Caddy doesn't see it. Always finish with `nh caddy
  reload`.
- **Manual edits to master are fine** — the user has a flat master Caddyfile
  with hand-written site blocks for ~25 projects. `nh caddy add` appends
  imports below those; `nh caddy remove` only touches matching import lines,
  not the hand-written content.

## Common Tasks

### Adding a new reverse-proxied project
```
nh caddy add vane --port 3000
nh caddy reload
```
Creates `~/Projects/<org>/vane/Caddyfile.local`, appends an import to master,
auto-registers, then reloads. The site is live at `vane.test`.

### Adding a static-file project
```
nh caddy add docs --static
nh caddy reload
```

### Listing what's currently wired up
```
nh caddy list
nh caddy list -v convivial-confs   # one project, with its path and routes
```

### Tearing down a project
```
nh caddy remove vane --purge   # also deletes Caddyfile.local
nh caddy reload
```

### Just disable an import (keep the file)
```
nh caddy remove vane           # leaves Caddyfile.local intact
nh caddy reload
```
Re-enable later with `nh caddy add vane` — it imports the existing file
as-is and prints "Using existing".

### Adopt a project that already has a Caddyfile.local
```
nh caddy add vane
nh caddy reload
```
Imports the existing file untouched and registers the project. Works for
files checked into a repo, written by hand, or kept from an earlier
`remove`.

## Key Files

- `dot-config/fish/functions/_nh_caddy.fish` — main dispatcher and all
  caddy subcommand implementations (`_nh_caddy`,
  `_nh_caddy_add`, `_nh_caddy_remove`, `_nh_caddy_list`, `_nh_caddy_reload`,
  `_nh_caddy_target`, `_nh_caddy_master`, `_nh_caddy_help`).
- `dot-config/fish/functions/_nh_project_resolve.fish` — project name → path.
- `dot-config/fish/functions/_nh_project_register.fish` — adds to registry.
- `dot-config/fish/functions/_nh_project_unregister.fish` — removes from
  registry.
- `dot-config/fish/functions/_nh_project_registry_file.fish` — returns
  registry path.
- `dot-config/fish/completions/nh.fish` — completions for `nh caddy *` and
  flags. Project-name completion calls `nh projects` to enumerate.
- `caddy/Caddyfile` (gitignored, per-machine) — the master file.
- `~/.local/state/nh/projects` — registry file (`name=path` lines).

## Fish Autoloading Note

The `_nh_project_*` helpers are split into per-function files (not bundled)
because fish autoloads functions by filename match. A bundled file like
`_nh_project.fish` would never autoload — no function named `_nh_project`
exists to trigger it. Always split helpers that are called from *outside*
their own module into per-function files.

The `_nh_caddy_*` helpers can stay bundled in `_nh_caddy.fish` because
they're only called from within `_nh_caddy`, which autoloads the file first.

## Related Skills

- `nh` — overview of the whole `nh` CLI.
- `nh-sync` — package reconciliation (separate concern).
