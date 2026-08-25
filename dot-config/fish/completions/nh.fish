# Completions for nh command
complete -c nh -f

set -l top_cmds rig setup outdated update sync add-keys claude caddy projects secrets wave help

# Top-level subcommands
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a rig -d "Configure this machine: setup, defaults, fonts"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a outdated -d "Check for outdated dependencies"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a update -d "Update brew, App Store, and asdf globals"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a sync -d "Reconcile installed vs tracked packages"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a add-keys -d "Add SSH keys to agent using keychain"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a claude -d "Open Claude Code in a named tab"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a caddy -d "Manage per-project Caddyfile.local imports"
complete -c nh -n "not __fish_seen_subcommand_from $top_cmds" -a projects -d "List projects (~/Projects plus registered externals)"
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

# sync sub-subcommands
complete -c nh -n "__fish_seen_subcommand_from sync; and not __fish_seen_subcommand_from keep remove skipped reset" -a keep -d "Find installed-but-not-tracked items (default)"
complete -c nh -n "__fish_seen_subcommand_from sync; and not __fish_seen_subcommand_from keep remove skipped reset" -a remove -d "Find tracked-but-not-installed items"
complete -c nh -n "__fish_seen_subcommand_from sync; and not __fish_seen_subcommand_from keep remove skipped reset" -a skipped -d "Show currently skipped items"
complete -c nh -n "__fish_seen_subcommand_from sync; and not __fish_seen_subcommand_from keep remove skipped reset" -a reset -d "Clear skip list"
complete -c nh -n "__fish_seen_subcommand_from sync" -s o -l only -xa "brew cask mas asdf emacs" -d "Only run one category"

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
complete -c nh -n "__fish_seen_subcommand_from caddy; and not __fish_seen_subcommand_from $caddy_subs" -a list -d "List projects currently imported into the master Caddyfile"
complete -c nh -n "__fish_seen_subcommand_from caddy; and not __fish_seen_subcommand_from $caddy_subs" -a reload -d "Gracefully reload the running Caddy server"
complete -c nh -n "__fish_seen_subcommand_from caddy; and not __fish_seen_subcommand_from $caddy_subs" -a help -d "Show caddy command help"

# caddy add/remove project name completion + flags
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from new add remove rm" -a "(nh projects)" -d "project"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from add new" -l domain -x -d "Domain to serve"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from add new" -l port -x -d "Reverse-proxy target port"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from add new" -l static -d "Generate a file_server template"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from add new" -l force -d "Regenerate Caddyfile.local even if it exists"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from remove rm" -l purge -d "Also delete the Caddyfile.local"
complete -c nh -n "__fish_seen_subcommand_from caddy; and __fish_seen_subcommand_from list ls" -l paths -d "Include the Caddyfile.local path"

# rig sub-subcommands
set -l rig_subs setup defaults fonts help
complete -c nh -n "__fish_seen_subcommand_from rig; and not __fish_seen_subcommand_from $rig_subs" -a setup -d "Run the full dotfiles setup script"
complete -c nh -n "__fish_seen_subcommand_from rig; and not __fish_seen_subcommand_from $rig_subs" -a defaults -d "Apply preferred macOS system settings"
complete -c nh -n "__fish_seen_subcommand_from rig; and not __fish_seen_subcommand_from $rig_subs" -a fonts -d "Install all Nerd Fonts via Homebrew"
complete -c nh -n "__fish_seen_subcommand_from rig; and not __fish_seen_subcommand_from $rig_subs" -a help -d "Show rig command help"
complete -c nh -n "__fish_seen_subcommand_from rig; and __fish_seen_subcommand_from setup" -l skip-mas -d "Skip Mac App Store apps"

# projects sub-subcommands + flags
set -l projects_subs list ls help
complete -c nh -n "__fish_seen_subcommand_from projects; and not __fish_seen_subcommand_from $projects_subs" -a list -d "List projects (the default)"
complete -c nh -n "__fish_seen_subcommand_from projects; and not __fish_seen_subcommand_from $projects_subs" -a help -d "Show projects command help"
complete -c nh -n "__fish_seen_subcommand_from projects" -s o -l org -x -a "(command ls ~/Projects 2>/dev/null)" -d "Only projects under this org"
complete -c nh -n "__fish_seen_subcommand_from projects" -l no-org -d "Only registered projects outside ~/Projects"
complete -c nh -n "__fish_seen_subcommand_from projects" -l paths -d "Include full filesystem paths"
