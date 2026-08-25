# nh rig subcommand
#
# Configures this machine as a whole — the rig — as opposed to a single tool.
#
#   nh rig setup [--skip-mas]   Full provision (bin/setup.sh)
#   nh rig defaults             Apply macOS system preferences
#   nh rig fonts                Install all Nerd Fonts via Homebrew
#
# Named `rig` rather than `machine`/`sys`/`os`: it has to cover Linux
# eventually, and `host` collides with Caddy vocabulary. Moved here from a
# top-level `nh setup` on 2026-08-25 to bring it under the noun-verb grammar;
# `defaults` and `fonts` were already phases 4 and 5 of setup.sh, so this just
# exposes them individually.
#
# setup.sh is idempotent (verified 2026-08-25): brew bundle upgrade, guarded
# asdf plugin/version installs, a shell check, and `defaults write` calls. It
# converges rather than no-ops, so re-running also pulls newer versions.

function _nh_rig_dotfiles_dir
    echo "$HOME/Projects/nhessler/dotfiles"
end

function _nh_rig_help
    echo "Usage: nh rig <command> [options]"
    echo ""
    echo "Configure this machine."
    echo ""
    echo "Commands:"
    echo "  setup [--skip-mas]  Run the full dotfiles setup script (idempotent)"
    echo "  defaults            Apply preferred macOS system settings"
    echo "  fonts               Install all Nerd Fonts via Homebrew"
    echo "  help                Show this help message"
    echo ""
    echo "'setup' runs everything, including defaults and fonts as its last two"
    echo "phases. The individual commands exist for re-running just one part."
end

# Run one of the dotfiles bin/ scripts under bash, forwarding extra args.
function _nh_rig_run_script -a script
    set -l script_path (_nh_rig_dotfiles_dir)/bin/$script
    if not test -f $script_path
        echo "Script not found: $script_path" >&2
        return 1
    end
    bash $script_path $argv[2..-1]
end

function _nh_rig_setup
    # Validate every argument before running anything. setup.sh silently
    # ignores args it doesn't recognise, so a bare `help` or a typo used to
    # provision the whole machine instead of printing usage.
    #
    # Bare `help` is deliberately NOT accepted here: it's a verb, and verbs
    # live at the group level (`nh rig help`). At the action level help is a
    # flag. `nh rig setup help` errors and points at --help.
    for arg in $argv
        switch $arg
            case -h --help
                _nh_rig_setup_help
                return 0
            case --skip-mas
                # valid — forwarded to setup.sh
            case '*'
                echo "nh rig setup: unknown argument '$arg'" >&2
                echo "Only --skip-mas is accepted. Run 'nh rig setup --help' for details." >&2
                return 1
        end
    end

    _nh_rig_run_script setup.sh $argv
end

function _nh_rig_setup_help
        echo "Usage: nh rig setup [--skip-mas]"
        echo ""
        echo "Run the dotfiles setup script. Safe to re-run — it converges."
        echo ""
        echo "Options:"
        echo "  --skip-mas    Skip Mac App Store apps (use if not signed in)"
        echo ""
        echo "Phases:"
        echo "  1. Brewfile packages (Homebrew formulae, casks, fonts)"
        echo "  2. ASDF plugins and latest language versions"
        echo "  3. Sets Fish as default shell"
        echo "  4. Installs Nerd Fonts      (also: nh rig fonts)"
        echo "  5. Applies macOS defaults   (also: nh rig defaults)"
end

function _nh_rig_defaults
    for arg in $argv
        switch $arg
            case -h --help
                echo "Usage: nh rig defaults"
                echo ""
                echo "Apply preferred macOS system settings (bin/macos-defaults.sh)."
                echo "Some changes need a logout or restart to take effect."
                echo "Takes no options — edit the script to change what it sets."
                return 0
            case '*'
                echo "nh rig defaults: takes no options (got '$arg')" >&2
                echo "Run 'nh rig defaults --help' for usage." >&2
                return 1
        end
    end

    # This one is definitionally macOS: it drives `defaults write` and quits
    # System Settings. Fail clearly rather than confusingly on other platforms.
    if test (uname) != Darwin
        echo "nh rig defaults: macOS only — this script drives 'defaults write'." >&2
        return 1
    end

    _nh_rig_run_script macos-defaults.sh
end

function _nh_rig_fonts
    for arg in $argv
        switch $arg
            case -h --help
                echo "Usage: nh rig fonts"
                echo ""
                echo "Install all Nerd Fonts via Homebrew (bin/install-nerd-fonts.sh)."
                echo "This is a large install — every matching font cask. Takes no options."
                return 0
            case '*'
                echo "nh rig fonts: takes no options (got '$arg')" >&2
                echo "Run 'nh rig fonts --help' for usage." >&2
                return 1
        end
    end

    _nh_rig_run_script install-nerd-fonts.sh
end

function _nh_rig
    if test (count $argv) -eq 0
        _nh_rig_help
        return 0
    end

    switch $argv[1]
        case setup
            _nh_rig_setup $argv[2..-1]
        case defaults
            _nh_rig_defaults $argv[2..-1]
        case fonts
            _nh_rig_fonts $argv[2..-1]
        case help -h --help
            _nh_rig_help
        case '*'
            echo "nh rig: unknown command '$argv[1]'" >&2
            echo ""
            _nh_rig_help
            return 1
    end
end
