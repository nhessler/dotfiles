# Name for a Claude Code session in the current directory:
#   <folder> - CC [<account>]
#
# Shared by `nh claude` (as the session name) and the bare `claude` wrapper
# (as the tuios window name), so both label a project the same way. CC is the
# harness; it's always Claude Code for now.

function _nh_claude_window_name -a account
    if test -z "$account"
        echo "_nh_claude_window_name: account required" >&2
        return 2
    end

    echo (basename (pwd))" - CC [$account]"
end
