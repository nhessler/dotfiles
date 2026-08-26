# Canonical dependency category list for nh deps.
#
# Single source of truth: `mark` validates against it; `status`, `outdated` and
# `update` all iterate it, so they present categories in the same order.
#
# macOS is deliberately last: it is the slowest check in `outdated`
# (softwareupdate -l) and a manual-action reminder in `update`, so it belongs at
# the end of both.
#
# Emits "key<TAB>Display Label" per line so both consumers need only this one
# function. Splitting the label lookup into a sibling helper would be an
# autoload hazard — fish resolves functions by filename, so a caller reaching
# for the helper before this function would not find it defined.

function _nh_deps_categories
    printf '%s\t%s\n' \
        homebrew "Homebrew" \
        asdf "ASDF" \
        appstore "App Store" \
        emacs "Emacs" \
        macos "macOS"
end
