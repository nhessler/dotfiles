# nh deps outdated subcommand ('nh outdated' is a supported top-level alias)

function _nh_outdated
    # Handle help flag
    if contains -- --help $argv; or contains -- -h $argv
        echo "Usage: nh deps outdated [-o|--only <category>]"
        echo ""
        echo "Check for outdated dependencies across your system."
        echo ""
        echo "Shows every category with two timestamps: last checked and"
        echo "last upgraded. To stamp those by hand without running a check"
        echo "or an upgrade, see: nh deps mark --help"
        echo ""
        echo "Options:"
        echo "  -o, --only <cat>   Check a single category (skips the slow"
        echo "                     macOS softwareupdate lookup)"
        echo ""
        echo "Categories: "(_nh_deps_categories | cut -f1 | string join ', ')
        echo ""
        echo "To see the timestamps without running any checks: nh deps status"
        echo ""
        echo "Timestamps:"
        echo "  ~/.local/state/nh/outdated-checks  (last check)"
        echo "  ~/.local/state/nh/upgrade-runs     (last upgrade)"
        echo ""
        echo "Alias: 'nh outdated' works at the top level."
        return 0
    end

    # `mark` moved up to `nh deps mark` (2026-08-26): outdated *displays* these
    # timestamps and mark *writes* them, so the writer no longer nests under the
    # reader. The old form always meant "checked", so translate it and point at
    # the new spelling rather than breaking muscle memory.
    if test (count $argv) -ge 1; and test "$argv[1]" = "mark"
        echo "nh: 'outdated mark' is now 'nh deps mark --checked'." >&2
        set -l rest $argv[2..-1]
        if test (count $rest) -eq 1; and test "$rest[1]" = "all"
            _nh_deps_mark --checked --all
        else
            _nh_deps_mark --checked $rest
        end
        return $status
    end

    # -o/--only lets you skip the slow macOS softwareupdate lookup.
    set -l only ""
    set -l i 1
    while test $i -le (count $argv)
        switch $argv[$i]
            case -o --only
                set i (math $i + 1)
                if test $i -gt (count $argv)
                    echo "nh deps outdated: --only requires a category" >&2
                    return 1
                end
                set only $argv[$i]
            case '*'
                echo "nh deps outdated: unexpected argument '$argv[$i]'" >&2
                echo "Run 'nh deps outdated --help' for usage." >&2
                return 1
        end
        set i (math $i + 1)
    end

    if test -n "$only"; and not contains -- $only (_nh_deps_categories | cut -f1)
        echo "nh deps outdated: unknown category '$only'" >&2
        echo "Valid categories: "(_nh_deps_categories | cut -f1 | string join ', ') >&2
        return 1
    end

    _nh_ensure_state_dir

    echo ""
    for cat in (_nh_deps_categories | cut -f1)
        if test -n "$only"; and test "$cat" != "$only"
            continue
        end
        switch $cat
            case homebrew
                _nh_outdated_homebrew
            case asdf
                _nh_outdated_asdf
            case macos
                _nh_outdated_macos
            case appstore
                _nh_outdated_appstore
            case emacs
                _nh_outdated_emacs
        end
        echo ""
    end
end

# Format the section header with both check and upgrade timestamps
function _nh_outdated_header -a label category
    set -l checked (_nh_get_last_checked $category)
    set -l upgraded (_nh_get_last_upgraded $category)
    echo "$label ($checked, $upgraded):"
end

#
# Individual checkers
#

function _nh_outdated_homebrew
    _nh_outdated_header "Homebrew" homebrew

    if not command -q brew
        echo "  brew not installed"
        return 1
    end

    set -l outdated (brew outdated --quiet)
    set -l count (count $outdated)

    if test $count -eq 0
        echo "  Everything up to date"
    else
        echo "  $count packages outdated:"
        for pkg in $outdated
            echo "    $pkg"
        end
        echo ""
        echo "  Run: brew upgrade"
    end

    _nh_set_last_checked homebrew
end

function _nh_outdated_asdf
    _nh_outdated_header "ASDF" asdf

    if not command -q asdf
        echo "  asdf not installed"
        return 1
    end

    set -l plugins (asdf plugin list 2>/dev/null)
    if test (count $plugins) -eq 0
        echo "  No plugins installed"
        _nh_set_last_checked asdf
        return 0
    end

    # Update plugins individually (--all hangs in asdf 0.18.x)
    echo "  Updating plugins..."
    for plugin in $plugins
        asdf plugin update $plugin >/dev/null 2>&1
    end

    set -l has_outdated 0

    for plugin in $plugins
        set -l latest (asdf latest $plugin 2>/dev/null)
        if test -z "$latest"
            continue
        end

        # Get installed versions, stripping the * prefix from current version
        set -l installed (asdf list $plugin 2>/dev/null | string trim | string replace -r '^\*' '')

        # Check if latest matches any installed version
        # Also compare base versions (strip -otp-XX suffix) for elixir-style versioning
        set -l latest_base (echo $latest | string replace -r -- '-otp-.*' '')
        set -l is_current 0
        set -l matched_ver ""
        for ver in $installed
            set -l ver_base (echo $ver | string replace -r -- '-otp-.*' '')
            if test "$ver" = "$latest"; or test "$ver_base" = "$latest_base"
                set is_current 1
                set matched_ver $ver
                break
            end
        end

        if test $is_current -eq 1
            echo "  $plugin: up to date ($matched_ver)"
        else
            set has_outdated 1
            set -l current_versions (string join ", " $installed)
            echo "  $plugin: $latest available (installed: $current_versions)"
        end
    end

    if test $has_outdated -eq 1
        echo ""
        echo "  Run: asdf install <plugin> <version>"
    end

    _nh_set_last_checked asdf
end

function _nh_outdated_macos
    _nh_outdated_header "macOS" macos

    echo "  Checking for updates (this may take a moment)..."

    # softwareupdate -l prints labels of available updates
    set -l output (softwareupdate -l 2>&1)
    set -l available (printf '%s\n' $output | grep -E '^\s*\*' | sed 's/^[[:space:]]*\*[[:space:]]*//')

    if test (count $available) -eq 0
        echo "  Everything up to date"
    else
        echo "  "(count $available)" updates available:"
        for update in $available
            echo "    $update"
        end
        echo ""
        echo "  Apply via System Settings → General → Software Update"
        echo "  Or: softwareupdate -i -a (may require restart)"
    end

    _nh_set_last_checked macos
end

function _nh_outdated_appstore
    _nh_outdated_header "App Store" appstore

    if command -q mas
        set -l outdated (mas outdated 2>/dev/null)
        set -l count (count $outdated)

        if test $count -eq 0
            echo "  Everything up to date"
        else
            echo "  $count apps outdated:"
            for app in $outdated
                echo "    $app"
            end
            echo ""
            echo "  Run: mas upgrade"
        end
    else
        echo "  Check manually: open -a 'App Store'"
        echo "  (Install 'mas' for CLI access: brew install mas)"
    end

    _nh_set_last_checked appstore
end

function _nh_outdated_emacs
    _nh_outdated_header "Emacs packages" emacs

    if not command -q emacs
        echo "  emacs not installed"
        return 1
    end

    echo "  Checking for updates..."
    # Package names come back tagged OUTDATED:, so Emacs's own chatter can't
    # be counted as a package; an archive that failed to download is
    # reported on its own.
    set -l output (emacs --batch \
        -l ~/.config/emacs/lisp/nh-package-archives.el \
        --eval '(package-initialize)' \
        --eval '(package-refresh-contents)' \
        --eval '(dolist (pkg (package--upgradeable-packages)) (message "OUTDATED:%s" pkg))' \
        2>&1)
    set -l outdated (string replace --filter OUTDATED: '' -- $output)
    set -l failed (string match --regex --groups-only "^Failed to download ‘(.*)’ archive" -- $output)

    for archive in $failed
        echo "  Couldn't reach the $archive archive; its packages weren't checked"
    end

    if test (count $outdated) -eq 0
        echo "  Everything up to date"
    else
        echo "  "(count $outdated)" packages outdated:"
        for pkg in $outdated
            echo "    $pkg"
        end
        echo ""
        echo "  Run: nh deps update"
    end

    _nh_set_last_checked emacs
end
