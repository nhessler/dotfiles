# Wrap `claude` so CLAUDE_CONFIG_DIR is auto-set from the current directory's
# account — the same cwd routing `nh claude` uses. This makes ad-hoc commands
# (`claude mcp add`, `claude config`, etc.) land on the right account without
# the `env CLAUDE_CONFIG_DIR=…` dance.
#
# Only injects the var when it isn't already set, so:
#   - an explicit `set -x CLAUDE_CONFIG_DIR …` or `env … claude` still wins
#   - inside a running session's shell (var already exported) it's respected
#   - `nh claude` is unaffected (it calls the binary via `env`, bypassing this)
#
# Falls back to the `nh` account when cwd doesn't map to anything.
#
# Inside tuios, the window is named "<folder> - CC [<account>]" while claude
# runs, so the session rail shows the project instead of "claude". The name is
# cleared on exit so the leftover shell doesn't keep an agent's label.
#
# Also refreshes the generated GitButler skill if `but` has updated since (see
# _nh_gitbutler_skill_refresh); a single stat when it hasn't.

function claude --description "claude with cwd-based account routing (sets CLAUDE_CONFIG_DIR)"
    _nh_gitbutler_skill_refresh

    if set -q CLAUDE_CONFIG_DIR
        command claude $argv
        return $status
    end

    set -l account (_nh_account_for_cwd)
    test -z "$account"; and set account nh

    set -lx CLAUDE_CONFIG_DIR (_nh_account_config_dir $account)
    _nh_tuios_name_window (_nh_claude_window_name $account)
    command claude $argv
    set -l code $status
    _nh_tuios_name_window ""
    return $code
end
