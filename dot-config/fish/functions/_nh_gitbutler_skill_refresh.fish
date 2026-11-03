# Keep a generated copy of GitButler's agent skill current, at
# ~/.local/state/nh/skills/gitbutler.
#
# GitButler builds its skill into the `but` binary and only writes it out on
# `but skill install`. The cask auto-updates (Homebrew skips it on upgrade), so
# like the `but` completions loader, this heals itself: it regenerates whenever
# the binary is newer than the copy. `test -nt` stats through the
# /opt/homebrew/bin/but symlink to the app's real binary.
#
# The copy is deliberately NOT linked in as a skill. Its own description says it
# replaces git everywhere, which would fire in plain-git repos. Instead the
# tracked gate skill at dot-claude.d/_shared/skills/gitbutler points here, and
# only for repos that pass its checks for using GitButler.
#
# Called on every `claude` / `nh claude` launch; a stat when nothing changed.

function _nh_gitbutler_skill_refresh
    command -q but; or return 0

    set -l dir (_nh_state_dir)/skills/gitbutler
    if test -f $dir/SKILL.md; and not test (command -v but) -nt $dir/SKILL.md
        return 0
    end

    # Generate into a temp dir first: a failed or partial run must not clobber
    # a working copy.
    mkdir -p (dirname $dir)
    set -l tmp $dir.(random).tmp
    if but skill install --path $tmp >/dev/null 2>&1; and test -f $tmp/SKILL.md
        rm -rf $dir
        mv $tmp $dir
    else
        rm -rf $tmp
        return 1
    end
end
