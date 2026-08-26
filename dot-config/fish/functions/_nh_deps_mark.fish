# nh deps mark — stamp dependency timestamps by hand.
#
#   nh deps mark (--checked | --upgraded) [--all | <category>...]
#
# Lives at the deps level rather than under `outdated`: `outdated` *displays*
# these timestamps and `mark` *writes* them, so nesting the writer under the
# reader was the original mistake.
#
# Own file, not bundled into _nh_deps.fish, because _nh_outdated calls it and
# fish autoloads by filename — bundling would leave it undefined when reached
# through the top-level `nh outdated` alias.
#
# No silent default: at least one of --checked/--upgraded is required. The old
# `nh outdated mark <cat>` quietly meant "checked", which is how _nh_update
# came to advertise a "mark as upgraded" that never actually happened.

function _nh_deps_mark_usage
    echo "Usage: nh deps mark (--checked | --upgraded) [--all | <category>...]"
    echo ""
    echo "Stamp dependency timestamps without running a check or an upgrade."
    echo ""
    echo "Flags (at least one required, both may be combined):"
    echo "  --checked      Stamp last-checked"
    echo "  --upgraded     Stamp last-upgraded"
    echo ""
    echo "Target (exactly one form required):"
    echo "  <category>...  One or more categories"
    echo "  --all          Every category"
    echo ""
    echo "Categories: "(_nh_deps_categories | cut -f1 | string join ', ')
    echo ""
    echo "Examples:"
    echo "  nh deps mark --upgraded macos            # after applying a macOS update by hand"
    echo "  nh deps mark --checked --upgraded emacs  # both at once"
    echo "  nh deps mark --checked --all             # explicit blanket stamp"
end

function _nh_deps_mark
    set -l do_checked 0
    set -l do_upgraded 0
    set -l do_all 0
    set -l cats

    for arg in $argv
        switch $arg
            case -h --help
                _nh_deps_mark_usage
                return 0
            case --checked
                set do_checked 1
            case --upgraded
                set do_upgraded 1
            case --all
                set do_all 1
            case '-*'
                echo "nh deps mark: unknown option '$arg'" >&2
                return 1
            case '*'
                set -a cats $arg
        end
    end

    # An unflagged mark is exactly what made the old hint lie. Require intent.
    if test $do_checked -eq 0; and test $do_upgraded -eq 0
        echo "nh deps mark: specify --checked and/or --upgraded" >&2
        echo "" >&2
        _nh_deps_mark_usage >&2
        return 1
    end

    if test $do_all -eq 1; and test (count $cats) -gt 0
        echo "nh deps mark: --all and explicit categories are mutually exclusive" >&2
        return 1
    end

    if test $do_all -eq 0; and test (count $cats) -eq 0
        echo "nh deps mark: name at least one category, or pass --all" >&2
        echo "" >&2
        _nh_deps_mark_usage >&2
        return 1
    end

    set -l valid (_nh_deps_categories | cut -f1)

    if test $do_all -eq 1
        set cats $valid
    else
        for c in $cats
            if not contains -- $c $valid
                echo "nh deps mark: unknown category '$c'" >&2
                echo "Valid categories: "(string join ', ' $valid) >&2
                return 1
            end
        end
    end

    _nh_ensure_state_dir

    for c in $cats
        set -l stamped
        if test $do_checked -eq 1
            _nh_set_last_checked $c
            set -a stamped checked
        end
        if test $do_upgraded -eq 1
            _nh_set_last_upgraded $c
            set -a stamped upgraded
        end
        echo "Marked $c "(string join " and " $stamped)"."
    end
end
