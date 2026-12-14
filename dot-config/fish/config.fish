# The following lines were added by Docker Desktop to add commands to your PATH.
# Commented out and replaced below: `export` works in fish (it ships a
# compatibility function) but it is not idiomatic, and the path is hardcoded.
# Left in place so Docker Desktop sees its own section and hopefully stops
# re-adding it after updates.
# export PATH="$PATH:/Users/nathan/.docker/bin"
set --global --append fish_user_paths $HOME/.docker/bin
# End of Docker Desktop section.

# XDG base directories, set explicitly to the spec defaults. On macOS many tools
# (Homebrew, tuios, lazygit, anything on Go's adrg/xdg) fall back to
# ~/Library/Application Support or ~/.homebrew when these are unset, which
# scatters config outside this repo. All four are set so config lands in
# dot-config/ while state, data and caches stay out of the repo in ~/.local.
# -gx, not -Ux: universal variables would be written into fish_variables.
set -gx XDG_CONFIG_HOME $HOME/.config
set -gx XDG_DATA_HOME $HOME/.local/share
set -gx XDG_STATE_HOME $HOME/.local/state
set -gx XDG_CACHE_HOME $HOME/.cache

# homebrew setup
set --global --prepend fish_user_paths $HOME/.local/bin
set --global --prepend fish_user_paths /opt/homebrew/sbin
set --global --prepend fish_user_paths /opt/homebrew/bin
set --global --prepend fish_user_paths /opt/homebrew/opt/curl/bin
set --global --prepend fish_user_paths /opt/homebrew/opt/libpq/bin

# obsidian setup
set --global --append fish_user_paths /Applications/Obsidian.app/Contents/MacOS

# hammerspoon cli setup
set --global --append fish_user_paths /Applications/Hammerspoon.app/Contents/Frameworks/hs

# monokai theme setup
source ~/.config/fish/color_syntax.fish

# direnv setup
direnv hook fish | source

# zoxide setup
zoxide init fish | source

# asdf setup
# source ~/.asdf/asdf.fish

# ASDF configuration code
if test -z $ASDF_DATA_DIR
    set _asdf_shims "$HOME/.asdf/shims"
else
    set _asdf_shims "$ASDF_DATA_DIR/shims"
end

# Do not use fish_add_path (added in Fish 3.2) because it
# potentially changes the order of items in PATH
#
# Always move the shims to the front, even when PATH already contains them.
# Nested shells (tmux and tuios panes, `fish -c`) inherit a PATH that has the
# shims, and fish_user_paths above then lands in front of them. A
# `contains` guard here skipped the prepend in that case, so Homebrew's
# elixir (pulled in by elixir-ls) shadowed asdf's in every multiplexer pane.
set -gx PATH $_asdf_shims (string match --invert -- $_asdf_shims $PATH)
set --erase _asdf_shims

# Rex puts its server's own `rex` first on PATH before this file runs, but the
# Homebrew prepends above land /opt/homebrew/bin, with a different build of
# `rex`, in front of it. Move it back to the front so `rex` matches the server.
# REX_BIN_DIR is only set in Rex terminals.
if set -q REX_BIN_DIR
    set -gx PATH $REX_BIN_DIR (string match --invert -- $REX_BIN_DIR $PATH)
end

# seshi's one command (~/.config/seshi/README.md), last so it shadows nothing.
if not contains -- $HOME/.config/seshi/bin $PATH
    set -gx PATH $PATH $HOME/.config/seshi/bin
end

# Don't forget to manually link asdf completions
# $> ln -s ~/.asdf/completions/asdf.fish ~/.config/fish/completions

# asdf-ruby: auto-install these gems with each new Ruby version
set -x ASDF_GEM_DEFAULT_PACKAGES_FILE "$HOME/.config/.default_gems"

# Enable IEx shell history
# set -Ux ERL_AFLAGS '-kernel shell_history enabled'

# Erlang config options
# set -Ux KERL_CONFIGURE_OPTIONS '--without-javac --without-jinterface --without-odbc --without-hipe --with-wx-config=/opt/homebrew/bin/wx-config'
# set -Ux KERL_BUILD_DOCS 'yes'

# starship setup
starship init fish | source

# fzf setup
fzf --fish | source

# fzf colors on Ghostty's Monokai Classic slots, matching the tuios session
# picker (6 blue, 5 purple, 8 gray, 15 white; #3e3d32 is the theme's
# selection gray). The picker adds fg:8 on top to gray out unopened projects.
set -gx FZF_DEFAULT_OPTS "--color=fg+:15:bold,bg+:#3e3d32,hl:6,hl+:6:bold,query:15,prompt:6,pointer:6,marker:5,header:7,info:8,separator:8,scrollbar:8,spinner:6,border:8,gutter:-1"

# for future potential ENV_VAR needs -- https://stackoverflow.com/questions/25632846/how-to-set-environment-variables-in-fish-shell

# default editor — emacsclient connects to running Emacs instance
set -gx EDITOR "emacsclient -t"
set -gx VISUAL "emacsclient -c"

# psql pager. With nothing set, psql falls back to `more`, which on macOS is
# less in a compatibility mode that exits silently at the end of the output.
# In a multi-statement run that drops you straight into the next query with
# no sign the pager closed. Real less stays open at (END) until q, and -S
# chops long lines (EXPLAIN plans) instead of wrapping them.
set -gx PSQL_PAGER "less -S"

# set gpg to look at terminal for passphrase
set -x GPG_TTY $(tty)

#set gigalixir identity path
set -Ux GIGALIXIR_IDENTITY_FILE "$HOME/.ssh/id_ed25519.gigalixir.convivialtech"

# setup direnv
direnv hook fish | source

set -g direnv_fish_mode eval_on_arrow    # trigger direnv at prompt, and on every arrow-based directory change (default)
# set -g direnv_fish_mode eval_after_arrow # trigger direnv at prompt, and only after arrow-based directory changes before executing command
# set -g direnv_fish_mode disable_arrow    # trigger direnv at prompt only, this is similar functionality to the original behavior
