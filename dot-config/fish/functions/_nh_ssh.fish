# nh ssh subcommand — SSH keys and hosts.
#
#   nh ssh load [--dry-run]   Load ~/.ssh's private keys into the agent (keychain)
#
# All helpers are bundled here (not split into per-function files) because
# they're only ever called from _nh_ssh, which autoloads this file first.

function _nh_ssh
    set -l subcmd $argv[1]
    set -l args $argv[2..-1]

    switch "$subcmd"
        case load
            _nh_ssh_load $args
        case help -h --help ''
            _nh_ssh_help
        case '*'
            echo "nh ssh: unknown command '$subcmd'" >&2
            echo ""
            _nh_ssh_help
            return 1
    end
end

function _nh_ssh_help
    echo "Usage: nh ssh <command> [options]"
    echo ""
    echo "SSH keys and hosts."
    echo ""
    echo "Commands:"
    echo "  load [--dry-run]   Load ~/.ssh's private keys into the agent (keychain)"
    echo "  help               Show this help message"
end

# nh ssh load
#
# Scans ~/.ssh for private keys and adds them to the agent, with the macOS
# keychain holding the passphrases.
function _nh_ssh_load
    set -l dry_run 0

    if contains -- --help $argv; or contains -- -h $argv
        echo "Usage: nh ssh load [--dry-run]"
        echo ""
        echo "Load SSH keys into the agent using the macOS keychain."
        echo ""
        echo "Options:"
        echo "  --dry-run    Show which keys would be loaded without loading them"
        echo ""
        echo "This scans ~/.ssh/ for private keys and adds them to the SSH agent"
        echo "using the macOS keychain for passphrase storage."
        return 0
    end

    if contains -- --dry-run $argv
        set dry_run 1
    end

    set -l ssh_dir "$HOME/.ssh"
    # Files to always skip
    set -l skip_files config known_hosts known_hosts.old authorized_keys environment agent.env

    set -l keys_found 0
    set -l keys_added 0

    echo "Scanning $ssh_dir for private keys..."
    echo ""

    for file in $ssh_dir/*
        # Skip directories
        if test -d $file
            continue
        end

        set -l filename (basename $file)

        # Skip public keys
        if string match -q '*.pub' $filename
            continue
        end

        # Skip known non-key files
        if contains $filename $skip_files
            continue
        end

        # Check if it's actually a private key by looking at contents
        if not grep -q 'PRIVATE KEY' $file 2>/dev/null
            continue
        end

        set keys_found (math $keys_found + 1)

        if test $dry_run -eq 1
            echo "  Would load: $filename"
        else
            echo "  Loading: $filename"
            ssh-add --apple-use-keychain $file 2>/dev/null
            if test $status -eq 0
                set keys_added (math $keys_added + 1)
            else
                echo "    Failed to load (may need passphrase in keychain first)"
            end
        end
    end

    echo ""
    if test $dry_run -eq 1
        echo "Found $keys_found private key(s). Run without --dry-run to load them."
    else
        echo "Loaded $keys_added of $keys_found key(s) into the agent."
    end
end
