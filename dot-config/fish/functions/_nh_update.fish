# nh deps update subcommand ('nh update' is a supported top-level alias)
#
# Split into per-category functions (2026-08-26) so -o/--only can run one,
# matching `status`, `outdated` and `track`. Categories and their order come
# from _nh_deps_categories, which puts macOS last — it is a manual-action
# reminder here rather than something this command can do for you.

function _nh_update_homebrew
    echo "=== Homebrew ==="
    if command -q brew
        brew update
        brew upgrade
        _nh_set_last_upgraded homebrew
    else
        echo "  brew not installed, skipping"
    end
end

function _nh_update_appstore
    echo "=== App Store ==="
    if command -q mas
        mas upgrade
        _nh_set_last_upgraded appstore
    else
        echo "  mas not installed, skipping"
    end
end

function _nh_update_asdf
    echo "=== ASDF Globals ==="
    if command -q asdf
        for plugin in (asdf plugin list)
            # asdf list sorts by name (4.0.10 before 4.0.2), so version-sort
            # after stripping the current-version * and before taking the last.
            set -l versions (asdf list $plugin 2>/dev/null | string trim | string replace '*' '' | sort -V)
            set -l latest $versions[-1]
            if test -n "$latest"
                # Prefer elixir's generic build over the same version's -otp-NN
                # one; it runs on any OTP that version supports.
                set -l generic (string replace -r -- '-otp-.*$' '' $latest)
                if contains -- $generic $versions
                    set latest $generic
                end
                echo "  Setting $plugin → $latest"
                asdf set --home $plugin $latest
            end
        end
        _nh_set_last_upgraded asdf
    else
        echo "  asdf not installed, skipping"
    end
end

function _nh_update_emacs
    echo "=== Emacs ==="
    if command -q emacs
        echo "  Refreshing package index..."
        # Upgrades run alphabetically in one Emacs, so a package can compile
        # against the old version of one it depends on (forge before
        # magit), leaving it without .elc files. The names come back tagged
        # UPGRADED: and get recompiled below in a fresh Emacs, which loads
        # only the new versions. Only those: recompiling everything also
        # invalidates every untouched package's native code, and the next
        # restart floods with native-compiler warnings.
        set -l upgraded
        emacs --batch \
            -l ~/.config/emacs/lisp/nh-package-archives.el \
            --eval '(package-initialize)' \
            --eval '(package-refresh-contents)' \
            --eval '(let ((names (package--upgradeable-packages))) (package-upgrade-all) (dolist (name names) (message "UPGRADED:%s" name)))' \
            2>&1 | while read -l line
            if string match -q 'UPGRADED:*' -- $line
                set -a upgraded (string replace UPGRADED: '' -- $line)
            else if not string match -qr '^(Contacting|Package|Done|Importing|$)' -- $line
                echo $line
            end
        end

        if test (count $upgraded) -gt 0
            echo "  Recompiling "(count $upgraded)" upgraded packages in a fresh Emacs..."
            emacs --batch \
                -l ~/.config/emacs/lisp/nh-package-archives.el \
                --eval '(package-initialize)' \
                --eval "(dolist (name '($upgraded)) (package-recompile (cadr (assq name package-alist))))" \
                2>&1 | grep "Error"
            echo "  Done"
        end
        _nh_set_last_upgraded emacs
    else
        echo "  emacs not installed, skipping"
    end
end

function _nh_update_macos
    echo "=== macOS ==="
    echo "  Apply manually via System Settings → General → Software Update"
    echo "  (Skipped here because updates may require restarts)"
    echo "  Mark as upgraded after applying: nh deps mark --upgraded macos"
end

function _nh_update -d "Update system packages and set asdf globals to latest installed"
    if contains -- --help $argv; or contains -- -h $argv
        echo "Usage: nh deps update [-o|--only <category>]"
        echo ""
        echo "Updates packages across your system:"
        echo "  - Homebrew formulae and casks"
        echo "  - ASDF: sets global versions to latest installed"
        echo "  - Mac App Store apps (via mas)"
        echo "  - Emacs packages (via batch mode)"
        echo "  - macOS: reminder only (manual due to potential restarts)"
        echo ""
        echo "Options:"
        echo "  -o, --only <cat>   Update a single category"
        echo ""
        echo "Categories: "(_nh_deps_categories | cut -f1 | string join ', ')
        echo ""
        echo "Alias: 'nh update' works at the top level."
        return 0
    end

    set -l only ""
    set -l i 1
    while test $i -le (count $argv)
        switch $argv[$i]
            case -o --only
                set i (math $i + 1)
                if test $i -gt (count $argv)
                    echo "nh deps update: --only requires a category" >&2
                    return 1
                end
                set only $argv[$i]
            case '*'
                echo "nh deps update: unexpected argument '$argv[$i]'" >&2
                echo "Run 'nh deps update --help' for usage." >&2
                return 1
        end
        set i (math $i + 1)
    end

    if test -n "$only"; and not contains -- $only (_nh_deps_categories | cut -f1)
        echo "nh deps update: unknown category '$only'" >&2
        echo "Valid categories: "(_nh_deps_categories | cut -f1 | string join ', ') >&2
        return 1
    end

    set -l first 1
    for cat in (_nh_deps_categories | cut -f1)
        if test -n "$only"; and test "$cat" != "$only"
            continue
        end
        if test $first -eq 0
            echo ""
        end
        set first 0

        switch $cat
            case homebrew
                _nh_update_homebrew
            case asdf
                _nh_update_asdf
            case appstore
                _nh_update_appstore
            case emacs
                _nh_update_emacs
            case macos
                _nh_update_macos
        end
    end

    echo ""
    echo "Done!"
end
