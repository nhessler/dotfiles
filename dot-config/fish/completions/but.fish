# Completions for GitButler's `but` CLI.
#
# This is a LOADER, not the completions themselves.
#
# `but` is a symlink into GitButler.app (/opt/homebrew/bin/but ->
# GitButler.app/Contents/MacOS/gitbutler-tauri), and the app auto-updates on
# its own schedule. That means there is no brew event — and no `nh deps update`
# run — reliably near an update to hang regeneration off. So the check lives
# here instead, and heals itself.
#
# Cost is nil: fish autoloads a completions file only when you type that
# command, so nothing here runs until the first `but <TAB>` of a session.
# `test -nt` stats through the symlink, so it compares against the app's real
# binary and fires when GitButler updates.
#
# Generated output goes to ~/.local/state/nh/completions/ rather than living
# here, so this tracked file stays small and stable instead of producing a
# 738-line diff on every GitButler release. It is one directory deeper than the
# glob in conf.d/load-local-state.fish, which only sources ~/.local/state/nh/*.fish.
#
# Regenerate by hand if ever needed:
#   but completions fish > ~/.local/state/nh/completions/but.fish

if command -q but
    set -l gen $HOME/.local/state/nh/completions/but.fish

    if not test -f $gen; or test (command -v but) -nt $gen
        mkdir -p (dirname $gen)
        # Write to a temp file first: a failed or partial generation must not
        # clobber working completions.
        set -l tmp $gen.(random).tmp
        if but completions fish >$tmp 2>/dev/null
            mv -f $tmp $gen
        else
            rm -f $tmp
        end
    end

    test -f $gen; and source $gen
end
