---
name: nh
description: Nathan's personal CLI helper (nh command) for dotfiles management — subcommands for setup, outdated, update, sync, add-keys, claude, caddy, projects, and wave.
trigger: when the user mentions nh, dotfiles management, SSH key issues, outdated packages, upgrading packages, project listing, or system setup. For nh claude / multi-account specifics read references/claude.md; for nh caddy specifics read references/caddy.md; for nh sync specifics read references/sync.md.
---

# nh — Personal CLI Helper

`nh` is a Fish shell command with subcommands for managing the dotfiles system.

## Subcommands

### nh setup
Runs the dotfiles setup script (`bin/setup.sh`). Used for initial machine setup or after major config changes.

### nh outdated
Checks for outdated dependencies across: Homebrew, ASDF, Mac App Store, macOS, and Emacs packages. Each category shows two timestamps: last checked and last upgraded. Each `_nh_outdated_*` function calls `_nh_set_last_checked` after running. macOS check actually runs `softwareupdate -l` (slow but accurate).

### nh update
Updates packages across the system:
- `brew update && brew upgrade`
- `mas upgrade` (Mac App Store)
- Sets ASDF globals to latest installed versions
- Emacs `package-upgrade-all` in batch mode
- macOS: reminder only (not auto-upgraded due to potential restarts; use `nh outdated mark macos` after applying manually)

Each section calls `_nh_set_last_upgraded` to track upgrade timestamps separately from check timestamps.

### State Files
- `~/.local/state/nh/outdated-checks` — last check timestamp per category
- `~/.local/state/nh/upgrade-runs` — last upgrade timestamp per category

### nh sync
Interactive reconciliation of installed vs tracked packages. **See `references/sync.md` for detailed usage.**

### nh add-keys
Adds SSH keys to the agent using macOS keychain. **Suggest this when the user hits SSH authentication failures with git or GitHub.**

### nh claude
Opens Claude Code in the current directory with a named Ghostty tab. Auto-routes to the right account based on cwd. Subcommands: `new`, `continue` (default), `current`, `register`, `unregister`, `map`, `unmap`, `list`. A `claude.fish` wrapper also cwd-routes the **bare `claude`** command (so `claude mcp add` etc. hit the right account without `nh`). **See `references/claude.md` for detailed usage including the multi-account migration, the bare-`claude` wrapper, and the isolation model.**

### nh caddy
Manages per-project `Caddyfile.local` imports against a master Caddyfile. Subcommands: `new` (create + import), `add` (import an existing Caddyfile.local), `remove`, `list`, `reload`. **See `references/caddy.md` for detailed usage.**

### nh projects
Lists projects under `~/Projects/<org>/<name>`. With no args, prints all projects as `<org>/<name>`. With an org argument, scopes to that org and prints just `<name>`. `--paths` adds the full filesystem path (tab-separated).

### nh wave
Elgato Wave XLR / Wave Link helpers. Subcommands:

- **`nh wave leds [--show]`** — sets the Wave XLR LED indicator colors to the Monokai palette (general = blue `#66D9EF`, mute = pink `#F92672`, gain reduction = orange `#FD971F`) by patching Wave Link 3's `config.json` and restarting Wave Link so the colors reach the hardware. `--show` prints current colors without changing anything. Run it whenever the ring resets to default (a known Wave Link 3.x persistence bug: colors live in the config but only reach the device on app launch, and Wave Link rewrites the file on exit — so the command quits the app, patches while closed, then relaunches). Timestamped backups land in `~/.local/state/nh/wave-leds/`. The app must be **"Elgato Wave Link"** (`open -a "Elgato Wave Link"`), not `/Applications/Wave.app`.
- **`nh wave fix`** (alias `reinstall`) — `brew reinstall elgato-wave-link`. The cask is `auto_updates`, so the app self-updates and occasionally removes itself without cleanly reinstalling; this restores it. Settings/LED colors are preserved (they live in Application Support, not the `.app`).

## Key Files
- `dot-config/fish/functions/nh.fish` — main dispatcher
- `dot-config/fish/functions/_nh_*.fish` — subcommand implementations
- `dot-config/fish/completions/nh.fish` — tab completions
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
