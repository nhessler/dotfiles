#!/usr/bin/env fish

function nh -d "Nathan Hessler's personal CLI helper"
    set -l DOTFILES_DIR "$HOME/Projects/nhessler/dotfiles"

    # No arguments - show help
    if test (count $argv) -eq 0
        _nh_help
        return 0
    end

    # Dispatch subcommands
    set -l cmd $argv[1]
    set -l args $argv[2..-1]

    switch $cmd
        case rig
            _nh_rig $args
        case setup
            # Moved under `nh rig` (2026-08-25). Kept as a pointer so muscle
            # memory gets a nudge instead of an unknown-command error.
            echo "nh: 'setup' is now 'nh rig setup'." >&2
            _nh_rig setup $args
        case deps
            _nh_deps $args
        case outdated
            # Documented top-level alias for `nh deps outdated` — highest
            # frequency command in nh, so the shortcut stays permanently.
            _nh_outdated $args
        case update
            # Documented top-level alias for `nh deps update`.
            _nh_update $args
        case sync
            # Moved to `nh deps track` (2026-08-25): the Brewfile is a curated
            # reinstall list, not a mirror, so "sync" was the wrong word.
            echo "nh: 'sync' is now 'nh deps track'." >&2
            _nh_sync $args
        case add-keys
            _nh_add_keys $args
        case claude
            _nh_claude $args
        case caddy
            _nh_caddy $args
        case projects
            _nh_projects $args
        case open
            # Documented top-level alias for `nh projects open` — the command
            # that starts every working session, so it earns the shortcut.
            _nh_projects open $args
        case secrets
            _nh_secrets $args
        case wave
            _nh_wave $args
        case help -h --help
            _nh_help
        case '*'
            echo "nh: unknown command '$cmd'"
            echo ""
            _nh_help
            return 1
    end
end

function _nh_help
    echo "Usage: nh <command> [options]"
    echo ""
    echo "Nathan Hessler's personal CLI helper."
    echo ""
    echo "Commands:"
    echo "  rig         Configure this machine: setup, defaults, fonts"
    echo "  deps        Dependencies: outdated, update, track"
    echo "  add-keys    Add SSH keys to agent using keychain"
    echo "  claude      Open Claude Code in a named tab"
    echo "  caddy       Manage per-project Caddyfile.local imports"
    echo "  projects    Projects (~/Projects plus registered externals): list, open"
    echo "  secrets     Manage machine-local fish env secrets (add/list/remove)"
    echo "  wave        Wave XLR helpers: leds (set colors), fix (reinstall)"
    echo "  help        Show this help message"
    echo ""
    echo "Aliases:"
    echo "  outdated    nh deps outdated"
    echo "  update      nh deps update"
    echo "  open        nh projects open"
    echo ""
    echo "Run 'nh <command> --help' for command-specific help."
end
