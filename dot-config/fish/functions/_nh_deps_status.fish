# nh deps status — show the timestamps without doing any work.
#
#   nh deps status
#
# A passive action: reads state, writes nothing. The same information appears
# in `nh deps outdated` headers, but only as a side effect of running all five
# checks — including `softwareupdate -l`, which is slow. This makes "when did
# I last look at this?" answerable instantly, and gives `nh deps mark` (the
# writer) a matching reader.

function _nh_deps_status
    set -l only ""

    set -l i 1
    while test $i -le (count $argv)
        switch $argv[$i]
            case -h --help
                echo "Usage: nh deps status [-o|--only <category>]"
                echo ""
                echo "Show when each category was last checked and last upgraded,"
                echo "without running any checks. Reads state only, writes nothing."
                echo ""
                echo "State files:"
                echo "  ~/.local/state/nh/outdated-checks   (last check)"
                echo "  ~/.local/state/nh/upgrade-runs      (last upgrade)"
                echo ""
                echo "Options:"
                echo "  -o, --only <cat>   Show a single category"
                echo ""
                echo "Categories: "(_nh_deps_categories | cut -f1 | string join ', ')
                echo ""
                echo "Refresh by running 'nh deps outdated'; stamp by hand with"
                echo "'nh deps mark --checked|--upgraded'."
                return 0
            case -o --only
                set i (math $i + 1)
                if test $i -gt (count $argv)
                    echo "nh deps status: --only requires a category" >&2
                    return 1
                end
                set only $argv[$i]
            case '*'
                echo "nh deps status: unexpected argument '$argv[$i]'" >&2
                echo "Run 'nh deps status --help' for usage." >&2
                return 1
        end
        set i (math $i + 1)
    end

    if test -n "$only"; and not contains -- $only (_nh_deps_categories | cut -f1)
        echo "nh deps status: unknown category '$only'" >&2
        echo "Valid categories: "(_nh_deps_categories | cut -f1 | string join ', ') >&2
        return 1
    end

    set_color --bold cyan
    echo "=== Dependency Timestamps ==="
    set_color normal

    for line in (_nh_deps_categories)
        set -l key (echo $line | cut -f1)
        set -l label (echo $line | cut -f2)
        if test -n "$only"; and test "$key" != "$only"
            continue
        end
        printf '  %-10s %s, %s\n' $label (_nh_get_last_checked $key) (_nh_get_last_upgraded $key)
    end

    echo ""
    echo "  Refresh: nh deps outdated       Stamp by hand: nh deps mark --help"
end
