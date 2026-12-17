# Completions for nh command
complete -c nh -f

set -l top_cmds deps rig setup outdated update sync ssh claude caddy projects open secrets wave help

# Top-level subcommands
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a rig -d "Configure this machine: setup, defaults, fonts"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a deps -d "Dependencies: outdated, update, track"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a outdated -d "(alias) nh deps outdated"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a update -d "(alias) nh deps update"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a ssh -d "SSH keys and hosts: load"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a claude -d "Open Claude Code in a named tab"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a caddy -d "Manage per-project Caddyfile.local imports"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a projects -d "Projects (~/Projects plus registered externals): list, open"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a open -d "(alias) nh projects open"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a secrets -d "Manage machine-local fish env secrets"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a wave -d "Wave XLR helpers: leds (set colors), fix (reinstall)"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a help -d "Show help message"

# wave sub-subcommands
set -l wave_subs leds fix reinstall help
complete -c nh -n "__fish_seen_subcommand_from wave; and not __fish_seen_subcommand_from $wave_subs" -a leds -d "Set Wave XLR LED colors (Monokai) and restart Wave Link"
complete -c nh -n "__fish_seen_subcommand_from wave; and not __fish_seen_subcommand_from $wave_subs" -a fix -d "Reinstall Wave Link (recover after a self-update removes it)"
complete -c nh -n "__fish_seen_subcommand_from wave; and __fish_seen_subcommand_from leds" -l show -d "Print current LED colors without changing them"

# secrets sub-subcommands
set -l secrets_subs add list ls remove rm edit reload path help
complete -c nh -n "__fish_seen_subcommand_from secrets; and not __fish_seen_subcommand_from $secrets_subs" -a add -d "Add/update a secret (prompts silently)"
complete -c nh -n "__fish_seen_subcommand_from secrets; and not __fish_seen_subcommand_from $secrets_subs" -a list -d "List secret names (never values)"
complete -c nh -n "__fish_seen_subcommand_from secrets; and not __fish_seen_subcommand_from $secrets_subs" -a remove -d "Remove a secret"
complete -c nh -n "__fish_seen_subcommand_from secrets; and not __fish_seen_subcommand_from $secrets_subs" -a edit -d "Open the secrets file in \$EDITOR"
complete -c nh -n "__fish_seen_subcommand_from secrets; and not __fish_seen_subcommand_from $secrets_subs" -a reload -d "Re-source the secrets file into the current shell"
complete -c nh -n "__fish_seen_subcommand_from secrets; and not __fish_seen_subcommand_from $secrets_subs" -a path -d "Print the secrets file path"
# secrets remove — complete NAME from existing secret names
complete -c nh -n "__fish_seen_subcommand_from secrets; and __fish_seen_subcommand_from remove rm" -a "(nh secrets list 2>/dev/null)" -d "secret"

# deps sub-subcommands
set -l deps_subs outdated update track sync mark status help
complete -c nh -n "__fish_seen_subcommand_from deps; and not __fish_seen_subcommand_from $deps_subs" -a outdated -d "Check for outdated dependencies"
complete -c nh -n "__fish_seen_subcommand_from deps; and not __fish_seen_subcommand_from $deps_subs" -a update -d "Update brew, App Store, asdf globals, Emacs"
complete -c nh -n "__fish_seen_subcommand_from deps; and not __fish_seen_subcommand_from $deps_subs" -a track -d "Reconcile installed vs tracked packages"
complete -c nh -n "__fish_seen_subcommand_from deps; and not __fish_seen_subcommand_from $deps_subs" -a status -d "Show timestamps without checking (passive)"
complete -c nh -n "__fish_seen_subcommand_from deps; and not __fish_seen_subcommand_from $deps_subs" -a mark -d "Stamp timestamps without checking/upgrading"
complete -c nh -n "__fish_seen_subcommand_from deps; and not __fish_seen_subcommand_from $deps_subs" -a help -d "Show deps command help"

# --only for status, outdated and update (the latter two also via their aliases). Note: track uses a different, finer-grained
# category vocabulary (brew, cask, mas, asdf, emacs), so it keeps its own list.
complete -c nh -n "__fish_seen_subcommand_from status outdated update" -s o -l only -xa "homebrew asdf appstore emacs macos" -d "Single category"

# deps mark (also reached via the retired `nh outdated mark`)
complete -c nh -n "__fish_seen_subcommand_from mark" -l checked -d "Stamp last-checked"
complete -c nh -n "__fish_seen_subcommand_from mark" -l upgraded -d "Stamp last-upgraded"
complete -c nh -n "__fish_seen_subcommand_from mark" -l all -d "Every category"
complete -c nh -n "__fish_seen_subcommand_from mark" -a "homebrew asdf appstore macos emacs" -d "category"

# deps track sub-subcommands (also reached via the retired `nh sync`)
set -l track_subs keep remove skipped reset
complete -c nh -n "__fish_seen_subcommand_from track sync; and not __fish_seen_subcommand_from $track_subs" -a keep -d "Find installed-but-not-tracked items (default)"
complete -c nh -n "__fish_seen_subcommand_from track sync; and not __fish_seen_subcommand_from $track_subs" -a remove -d "Find tracked-but-not-installed items"
complete -c nh -n "__fish_seen_subcommand_from track sync; and not __fish_seen_subcommand_from $track_subs" -a skipped -d "Show currently skipped items"
complete -c nh -n "__fish_seen_subcommand_from track sync; and not __fish_seen_subcommand_from $track_subs" -a reset -d "Clear skip list"
complete -c nh -n "__fish_seen_subcommand_from track sync" -s o -l only -xa "brew cask mas asdf emacs" -d "Only run one category"

# claude sub-subcommands (flat surface)
set -l claude_subs continue new current register unregister map unmap list ls help
complete -c nh -n "__fish_seen_subcommand_from claude; and not __fish_seen_subcommand_from $claude_subs" -a continue -d "Resume the most recent conversation (default)"
complete -c nh -n "__fish_seen_subcommand_from claude; and not __fish_seen_subcommand_from $claude_subs" -a new -d "Start a fresh conversation"
complete -c nh -n "__fish_seen_subcommand_from claude; and not __fish_seen_subcommand_from $claude_subs" -a current -d "Show the active account for the current directory"
complete -c nh -n "__fish_seen_subcommand_from claude; and not __fish_seen_subcommand_from $claude_subs" -a register -d "Register an account from dot-claude.d/<account>/"
complete -c nh -n "__fish_seen_subcommand_from claude; and not __fish_seen_subcommand_from $claude_subs" -a unregister -d "Unregister an account"
complete -c nh -n "__fish_seen_subcommand_from claude; and not __fish_seen_subcommand_from $claude_subs" -a map -d "Route ~/Projects/<path>/ to an account"
complete -c nh -n "__fish_seen_subcommand_from claude; and not __fish_seen_subcommand_from $claude_subs" -a unmap -d "Remove a mapping"
complete -c nh -n "__fish_seen_subcommand_from claude; and not __fish_seen_subcommand_from $claude_subs" -a list -d "Show all accounts and the orgs that route to each"
complete -c nh -n "__fish_seen_subcommand_from claude; and not __fish_seen_subcommand_from $claude_subs" -a help -d "Show help message"

# claude register — complete from dot-claude.d/ entries
complete -c nh -n "__fish_seen_subcommand_from claude; and __fish_seen_subcommand_from register" -a "(command ls ~/Projects/nhessler/dotfiles/dot-claude.d 2>/dev/null)" -d "available account"

# claude unregister — complete from currently-registered accounts (excluding nh)
complete -c nh -n "__fish_seen_subcommand_from claude; and __fish_seen_subcommand_from unregister" -a "(command ls ~/.claude.d 2>/dev/null | grep -v '^nh\$')" -d "registered account"

# claude unmap — complete from existing mappings
complete -c nh -n "__fish_seen_subcommand_from claude; and __fish_seen_subcommand_from unmap" -a "(cut -d= -f1 ~/.local/state/nh/account-orgs 2>/dev/null)" -d "mapped path"

# claude map — complete second arg (account) from registered accounts
complete -c nh -n "__fish_seen_subcommand_from claude; and __fish_seen_subcommand_from map" -a "(command ls ~/.claude.d 2>/dev/null; or echo nh)" -d "registered account"

# caddy sub-subcommands
set -l caddy_subs new add remove rm list ls reload help
complete -c nh -n "__fish_seen_subcommand_from caddy; and not __fish_seen_subcommand_from $caddy_subs" -a add -d "Link a project's Caddyfile.local into the master (generates one if absent)"
complete -c nh -n "__fish_seen_subcommand_from caddy; and not __fish_seen_subcommand_from $caddy_subs" -a remove -d "Remove import from master (use --purge to also delete file)"
complete -c nh -n "__fish_seen_subcommand_from caddy; and not __fish_seen_subcommand_from $caddy_subs" -a list -d "Sites and their ports, grouped by project"
complete -c nh -n "__fish_seen_subcommand_from caddy; and not __fish_seen_subcommand_from $caddy_subs" -a reload -d "Gracefully reload the running Caddy server"
complete -c nh -n "__fish_seen_subcommand_from caddy; and not __fish_seen_subcommand_from $caddy_subs" -a help -d "Show caddy command help"

# caddy add/remove project name completion + flags
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from new add remove rm" -a "(nh projects)" -d "project"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from add new" -l domain -x -d "Domain to serve"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from add new" -l port -x -d "Reverse-proxy target port"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from add new" -l static -d "Generate a file_server template"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from add new" -l force -d "Regenerate Caddyfile.local even if it exists"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from remove rm" -l purge -d "Also delete the Caddyfile.local"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from list ls" -s v -l verbose -d "Also show Caddyfile paths, and routes with their ports"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from list ls" -a "(string match -rg '^import \"?.*/([^/]+)/Caddyfile\.local\"?\$' < (nh caddy help | string match -rg '^Master Caddyfile: (.*)') 2>/dev/null; echo caddy)" -d "project"

# rig sub-subcommands
set -l rig_subs setup defaults fonts help
complete -c nh -n "__fish_seen_subcommand_from rig; and not __fish_seen_subcommand_from $rig_subs" -a setup -d "Run the full dotfiles setup script"
complete -c nh -n "__fish_seen_subcommand_from rig; and not __fish_seen_subcommand_from $rig_subs" -a defaults -d "Apply preferred macOS system settings"
complete -c nh -n "__fish_seen_subcommand_from rig; and not __fish_seen_subcommand_from $rig_subs" -a fonts -d "Install all Nerd Fonts via Homebrew"
complete -c nh -n "__fish_seen_subcommand_from rig; and not __fish_seen_subcommand_from $rig_subs" -a help -d "Show rig command help"
complete -c nh -n "__fish_seen_subcommand_from rig; and __fish_seen_subcommand_from setup" -l skip-mas -d "Skip Mac App Store apps"

# projects sub-subcommands + flags
set -l projects_subs list ls open help
complete -c nh -n "__fish_seen_subcommand_from projects; and not __fish_seen_subcommand_from $projects_subs" -a list -d "List projects (the default)"
complete -c nh -n "__fish_seen_subcommand_from projects; and not __fish_seen_subcommand_from $projects_subs" -a open -d "Open a project's session in Rex or tuios"
complete -c nh -n "__fish_seen_subcommand_from projects; and not __fish_seen_subcommand_from $projects_subs" -a help -d "Show projects command help"
complete -c nh -n "__fish_seen_subcommand_from projects; and not __fish_seen_subcommand_from open" -s o -l org -x -a "(command ls ~/Projects 2>/dev/null)" -d "Only projects under this org"
complete -c nh -n "__fish_seen_subcommand_from projects; and not __fish_seen_subcommand_from open" -l no-org -d "Only registered projects outside ~/Projects"
complete -c nh -n "__fish_seen_subcommand_from projects; and not __fish_seen_subcommand_from open" -l paths -d "Include full filesystem paths"
# open (nh projects open, and its alias nh open): project names
complete -c nh -n "__fish_seen_subcommand_from open" -a "(nh projects)" -d "project"

# ssh sub-subcommands
set -l ssh_subs load help
complete -c nh -n "__fish_seen_subcommand_from ssh; and not __fish_seen_subcommand_from $ssh_subs" -a load -d "Load ~/.ssh's private keys into the agent (keychain)"
complete -c nh -n "__fish_seen_subcommand_from ssh; and not __fish_seen_subcommand_from $ssh_subs" -a help -d "Show ssh command help"
complete -c nh -n "__fish_seen_subcommand_from ssh; and __fish_seen_subcommand_from load" -l dry-run -d "Show which keys would be loaded"
