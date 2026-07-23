# nh secrets subcommand — manage machine-local fish environment secrets.
#
#   nh secrets add NAME [VALUE]   Add/update a secret (prompts silently if no VALUE)
#   nh secrets list               List secret NAMES (never values)
#   nh secrets remove NAME        Remove a secret (alias: rm)
#   nh secrets edit               Open the secrets file in $EDITOR
#   nh secrets path               Print the secrets file path
#
# Secrets live OUTSIDE the dotfiles git tree at ~/.local/state/nh/secrets.fish
# (chmod 600), loaded early by conf.d/load-local-state.fish. They are NEVER
# stored with `set -U` because fish_variables IS tracked in git.
#
# All helpers are bundled here (not split into per-function files) because
# they're only ever called from _nh_secrets, which autoloads this file first.

function _nh_secrets
    set -l subcmd $argv[1]
    set -l args $argv[2..-1]

    switch "$subcmd"
        case add
            _nh_secrets_add $args
        case list ls
            _nh_secrets_list $args
        case remove rm
            _nh_secrets_remove $args
        case edit
            _nh_secrets_edit $args
        case reload
            _nh_secrets_reload $args
        case path
            _nh_secrets_path $args
        case help -h --help ''
            _nh_secrets_help
        case '*'
            echo "nh secrets: unknown command '$subcmd'" >&2
            echo ""
            _nh_secrets_help
            return 1
    end
end

# Path to the machine-local secrets file (outside the git tree).
function _nh_secrets_file
    echo (_nh_state_dir)/secrets.fish
end

function _nh_secrets_help
    echo "Usage: nh secrets <command> [options]"
    echo ""
    echo "Manage machine-local fish environment secrets."
    echo "Stored outside the dotfiles git tree at "(_nh_secrets_file)" (chmod 600),"
    echo "loaded early via conf.d/load-local-state.fish."
    echo ""
    echo "Commands:"
    echo "  add NAME [VALUE]   Add/update a secret (prompts silently if VALUE omitted)"
    echo "  list               List secret names (never prints values)"
    echo "  remove NAME        Remove a secret (alias: rm)"
    echo "  edit               Open the secrets file in \$EDITOR (reloads current shell)"
    echo "  reload             Re-source the secrets file into the current shell"
    echo "  path               Print the secrets file path"
    echo "  help               Show this help message"
    echo ""
    echo "Secrets are NEVER stored with 'set -U' — fish_variables is tracked in git."
end

# A legal environment-variable identifier.
function _nh_secrets_valid_name
    string match -qr '^[A-Za-z_][A-Za-z0-9_]*$' -- $argv[1]
end

# Ensure the secrets dir + file exist, with a header and locked-down perms.
function _nh_secrets_ensure_file
    set -l file (_nh_secrets_file)
    set -l dir (dirname $file)
    test -d $dir; or mkdir -p $dir
    if not test -f $file
        printf '%s\n' \
            "# nh secrets — machine-local fish environment secrets (managed by \`nh secrets\`)." \
            "# Loaded early by ~/.config/fish/conf.d/load-local-state.fish." \
            "# NOT tracked in git; lives outside the dotfiles tree on purpose." \
            "# Don't hand-edit as \`set -U\` — use \`nh secrets add|remove|edit\`." \
            "" >$file
    end
    chmod 600 $file
end

function _nh_secrets_add
    if contains -- --help $argv; or contains -- -h $argv
        echo "Usage: nh secrets add NAME [VALUE]"
        echo ""
        echo "Add or update a fish environment secret. If VALUE is omitted you're"
        echo "prompted for it silently — it won't echo to the screen or land in"
        echo "shell history (preferred; passing VALUE inline leaves it in history)."
        echo "Applies to the current shell immediately and to all future shells."
        return 0
    end

    set -l name $argv[1]
    if test -z "$name"
        echo "nh secrets add: NAME is required" >&2
        echo "Usage: nh secrets add NAME [VALUE]" >&2
        return 1
    end
    if not _nh_secrets_valid_name $name
        echo "nh secrets add: '$name' is not a valid variable name" >&2
        echo "(letters, digits, underscore; must not start with a digit)" >&2
        return 1
    end

    # Value: from argv if given, else prompt silently. Quote multi-word values.
    set -l value
    if set -q argv[2]
        if set -q argv[3]
            echo "nh secrets add: too many arguments — quote the value if it has spaces" >&2
            return 1
        end
        set value $argv[2]
    else
        read -s -P "Value for $name: " value
        echo ""
        if test -z "$value"
            echo "nh secrets add: empty value; nothing written" >&2
            return 1
        end
    end

    _nh_secrets_ensure_file
    set -l file (_nh_secrets_file)

    # Upsert: drop any existing definition for NAME, then append the new one.
    # `string escape` produces a token fish re-parses back to the exact value.
    set -l tmp (mktemp)
    grep -vE "^set -gx $name " $file >$tmp
    printf 'set -gx %s %s\n' $name (string escape -- $value) >>$tmp
    mv $tmp $file
    chmod 600 $file

    # Apply to the current shell too, so it's usable without opening a new one.
    set -gx $name $value

    echo "Stored secret '$name' (value hidden). Active now and in new shells."
end

function _nh_secrets_list
    set -l file (_nh_secrets_file)
    if not test -f $file
        echo "No secrets set. Add one with: nh secrets add NAME" >&2
        return 0
    end
    set -l names (grep -E '^set -gx ' $file | string replace -rf '^set -gx (\S+) .*' '$1')
    if test (count $names) -eq 0
        echo "No secrets set. Add one with: nh secrets add NAME" >&2
        return 0
    end
    for n in $names
        echo $n
    end
end

function _nh_secrets_remove
    set -l name $argv[1]
    if test -z "$name"
        echo "nh secrets remove: NAME is required" >&2
        echo "Usage: nh secrets remove NAME" >&2
        return 1
    end
    if not _nh_secrets_valid_name $name
        echo "nh secrets remove: '$name' is not a valid variable name" >&2
        return 1
    end

    set -l file (_nh_secrets_file)
    if not test -f $file
        echo "nh secrets remove: no secrets file yet" >&2
        return 1
    end
    if not grep -qE "^set -gx $name " $file
        echo "nh secrets remove: no secret named '$name'" >&2
        return 1
    end

    set -l tmp (mktemp)
    grep -vE "^set -gx $name " $file >$tmp
    mv $tmp $file
    chmod 600 $file

    set -e $name
    echo "Removed secret '$name'."
end

function _nh_secrets_edit
    _nh_secrets_ensure_file
    set -l file (_nh_secrets_file)
    set -l editor $EDITOR
    test -n "$editor"; or set editor vi
    $editor $file
    chmod 600 $file
    # Pick up added/changed values in the current shell. Removals won't unset
    # here (re-sourcing can't detect deletions) — a new shell will clear them.
    _nh_secrets_source
    echo "Reloaded edited secrets into the current shell."
end

# Source the secrets file into the current shell. Applies set -gx adds/changes;
# does NOT unset vars removed from the file (re-sourcing can't detect deletions).
function _nh_secrets_source
    set -l file (_nh_secrets_file)
    test -f $file; or return 1
    source $file
end

function _nh_secrets_reload
    if contains -- --help $argv; or contains -- -h $argv
        echo "Usage: nh secrets reload"
        echo ""
        echo "Re-source the secrets file into the current shell — picks up values"
        echo "added or changed in another tab or via 'nh secrets edit'. Entries"
        echo "removed elsewhere won't unset until you open a new shell."
        return 0
    end
    if not _nh_secrets_source
        echo "nh secrets reload: no secrets file yet" >&2
        return 1
    end
    echo "Reloaded secrets into the current shell."
    echo "(Adds/changes apply; entries removed elsewhere clear on next shell.)"
end

function _nh_secrets_path
    echo (_nh_secrets_file)
end
