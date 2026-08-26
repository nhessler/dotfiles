# nh deps subcommand
#
# Dependency management across Homebrew, ASDF, Mac App Store, macOS and Emacs.
#
#   nh deps outdated [mark <cat>|mark all]
#   nh deps update
#   nh deps track [keep|remove|skipped|reset] [-o|--only <cat>]
#
# Grouped 2026-08-25 to bring these under the noun-verb grammar. `nh outdated`
# and `nh update` stay as supported top-level aliases — they're the highest
# frequency commands in nh, and the shortcut is worth the redundancy (the same
# call Docker made keeping `docker ps` alongside `docker container ls`).
#
# `track` was `nh sync`. Renamed because the Brewfile is a curated cross-machine
# reinstall list, not an install mirror — "sync" implied a bidirectional
# mirroring it never did. Its keep|remove|skipped|reset sub-verbs are unchanged,
# which is also why it couldn't simply be called `keep`: that name was already
# taken one level down.
#
# Implementations still live in _nh_outdated.fish, _nh_update.fish and
# _nh_sync.fish. The first two keep their names because the aliases keep those
# commands alive. _nh_sync kept its name deliberately: renaming it would mean
# churning 27 private _nh_sync_* helpers for no user-visible gain.

function _nh_deps_help
    echo "Usage: nh deps <command> [options]"
    echo ""
    echo "Manage dependencies across Homebrew, ASDF, Mac App Store, macOS and Emacs."
    echo ""
    echo "Commands:"
    echo "  status [-o cat]         Show timestamps without checking (passive)"
    echo "  outdated [-o cat]       Check for outdated dependencies"
    echo "  update [-o cat]         Update brew, App Store, asdf globals, Emacs"
    echo "  track [sub] [-o cat]    Reconcile installed vs tracked packages"
    echo "  mark --checked|--upgraded <cat>...|--all"
    echo "                          Stamp timestamps without checking/upgrading"
    echo "  help                    Show this help message"
    echo ""
    echo "Aliases: 'nh outdated' and 'nh update' also work at the top level."
    echo ""
    echo "Run 'nh deps <command> --help' for command-specific help."
end

function _nh_deps
    if test (count $argv) -eq 0
        _nh_deps_help
        return 0
    end

    switch $argv[1]
        case outdated
            _nh_outdated $argv[2..-1]
        case update
            _nh_update $argv[2..-1]
        case track
            _nh_sync $argv[2..-1]
        case mark
            _nh_deps_mark $argv[2..-1]
        case status
            _nh_deps_status $argv[2..-1]
        case sync
            # Pointer for muscle memory — see the header for why it was renamed.
            echo "nh deps: 'sync' is now 'nh deps track'." >&2
            _nh_sync $argv[2..-1]
        case help -h --help
            _nh_deps_help
        case '*'
            echo "nh deps: unknown command '$argv[1]'" >&2
            echo ""
            _nh_deps_help
            return 1
    end
end
