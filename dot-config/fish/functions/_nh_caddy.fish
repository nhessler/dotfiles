# nh caddy subcommand
#
# Manages per-project Caddyfile.local files and their import lines in the
# master Caddyfile.
#
#   nh caddy add [project] [--domain D] [--port P] [--static] [--force]
#   nh caddy remove [project] [--purge]
#   nh caddy list [project] [--verbose]
#   nh caddy reload
#
# The master Caddyfile defaults to ~/Projects/nhessler/dotfiles/caddy/Caddyfile
# and can be overridden via $NH_CADDY_FILE.

function _nh_caddy_master
    if set -q NH_CADDY_FILE
        echo $NH_CADDY_FILE
    else
        echo "$HOME/Projects/nhessler/dotfiles/caddy/Caddyfile"
    end
end

function _nh_caddy_help
    echo "Usage: nh caddy <command> [options]"
    echo ""
    echo "Manage per-project Caddyfile.local files."
    echo ""
    echo "Commands:"
    echo "  add [project]       Link a project's Caddyfile.local into the master"
    echo "                      (generates one from a template if absent)"
    echo "  remove [project]    Remove import from master (use --purge to also delete the file)"
    echo "  list [project]      Sites and the ports they use, grouped by project"
    echo "                      ('caddy' = sites in the master Caddyfile itself)"
    echo "  reload              Gracefully reload the running Caddy server"
    echo "  help                Show this help message"
    echo ""
    echo "Options for 'add' (used only when generating a Caddyfile.local):"
    echo "  --domain <host>     Domain to serve (default: <project>.test)"
    echo "  --port <port>       Generate a reverse_proxy to localhost:<port>"
    echo "  --static            Generate a file_server rooted at the project dir"
    echo "  --force             Regenerate even if Caddyfile.local exists (overwrites)"
    echo ""
    echo "Options for 'remove':"
    echo "  --purge             Also delete the project's Caddyfile.local"
    echo ""
    echo "Options for 'list':"
    echo "  --verbose, -v       Also show each project's Caddyfile path, and each site's"
    echo "                      routes (paths, @matchers) with their ports"
    echo ""
    echo "Master Caddyfile: "(_nh_caddy_master)
    echo "Override with NH_CADDY_FILE environment variable."
end

function _nh_caddy
    set -l subcmd $argv[1]
    set -l args $argv[2..-1]

    switch "$subcmd"
        case add
            _nh_caddy_add $args
        case new
            # Merged into `add` (2026-08-24): creating and linking are one intent,
            # and the file's prior existence is an implementation detail. Kept as a
            # pointer so muscle memory gets a nudge instead of an unknown-command.
            echo "nh caddy: 'new' is now 'add' — it generates a Caddyfile.local when one doesn't exist." >&2
            _nh_caddy_add $args
        case remove rm
            _nh_caddy_remove $args
        case list ls
            _nh_caddy_list $args
        case reload
            _nh_caddy_reload $args
        case help -h --help ''
            _nh_caddy_help
        case '*'
            echo "nh caddy: unknown command '$subcmd'" >&2
            echo ""
            _nh_caddy_help
            return 1
    end
end

# Resolve "project arg or cwd" → (name, path). Echoes "name<TAB>path".
# Paths are canonical (realpath) so import lines in the master Caddyfile
# match exactly regardless of which symlinked spelling the project came in as.
function _nh_caddy_target -a project_arg
    if test -z "$project_arg"
        set -l path (realpath (pwd))
        echo (basename $path)\t$path
        return 0
    end

    set -l resolved (_nh_project_resolve $project_arg)
    if test $status -ne 0
        return 1
    end

    # Project name for display is the last path segment.
    echo (basename $resolved)\t$resolved
end

# Serialize the master-Caddyfile import line for a Caddyfile.local path.
# The ONLY constructor writers may use: always quotes, so spaced paths are
# valid Caddy syntax and every writer emits byte-identical lines (add/remove
# match by exact string). Readers stay tolerant of hand-written unquoted
# lines — see the grep -e pairs in add/remove and the list regex.
function _nh_caddy_import_line -a local_file
    if string match -rq '["\n]' -- $local_file
        echo "Cannot serialize path for Caddyfile import (contains a quote or newline): $local_file" >&2
        return 1
    end
    echo "import \"$local_file\""
end

# Link a project's Caddyfile.local into the master, generating one from a
# template when it doesn't exist yet. One intent — "serve this project" — so
# whether the file already existed is reported, not asked about up front.
# --force regenerates over an existing file.
function _nh_caddy_add
    set -l project ""
    set -l domain ""
    set -l port ""
    set -l static_mode 0
    set -l force 0

    set -l i 1
    while test $i -le (count $argv)
        set -l arg $argv[$i]
        switch $arg
            case --help -h
                _nh_caddy_help
                return 0
            case --domain
                set i (math $i + 1)
                set domain $argv[$i]
            case --port
                set i (math $i + 1)
                set port $argv[$i]
            case --static
                set static_mode 1
            case --force
                set force 1
            case '-*'
                echo "nh caddy add: unknown option '$arg'" >&2
                return 1
            case '*'
                if test -n "$project"
                    echo "nh caddy add: too many arguments" >&2
                    return 1
                end
                set project $arg
        end
        set i (math $i + 1)
    end

    set -l target (_nh_caddy_target $project)
    if test $status -ne 0
        return 1
    end

    set -l name (echo $target | cut -f1)
    set -l path (echo $target | cut -f2)
    set -l local_file "$path/Caddyfile.local"

    # Serialize the import line up front so an unserializable path fails
    # before any file is written.
    set -l import_line (_nh_caddy_import_line $local_file)
    if test $status -ne 0
        return 1
    end

    # Check the master before generating, so a missing master can't leave a
    # freshly written Caddyfile.local orphaned behind a failure.
    set -l master (_nh_caddy_master)
    if not test -f $master
        echo "Master Caddyfile not found: $master" >&2
        echo "Set NH_CADDY_FILE or create the file, then re-run." >&2
        return 1
    end

    set -l existed 0
    if test -e $local_file
        set existed 1
    end

    set -l generate 0
    if test $existed -eq 0; or test $force -eq 1
        set generate 1
    end

    if test $generate -eq 1
        if test -z "$domain"
            set domain "$name.test"
        end

        # Hostnames can never contain whitespace — this is invalid input, not a
        # quoting problem. Catches spaced project names via the derived default.
        if string match -rq '\s' -- $domain
            echo "Domain '$domain' contains whitespace — not a valid hostname." >&2
            echo "Pass an explicit domain: nh caddy add $name --domain <host>" >&2
            return 1
        end

        set -l template
        if test -n "$port"
            set template "$domain {
    tls internal
    reverse_proxy localhost:$port
}
"
        else if test $static_mode -eq 1
            set template "$domain {
    tls internal
    root * \"$path\"
    file_server
}
"
        else
            set template "# Fill in your site config. Examples:
#
# $domain {
#     tls internal
#     reverse_proxy localhost:PORT
# }
#
# $domain {
#     tls internal
#     root * \"$path\"
#     file_server
# }
"
        end

        printf '%s' "$template" > $local_file
        if test $existed -eq 1
            echo "Overwrote $local_file (--force)"
        else
            echo "Created $local_file"
        end
    else
        # Template flags only apply when generating. Say so rather than
        # silently ignoring them — a passed --port that did nothing is the
        # kind of thing you discover much later, via a 502.
        if test -n "$domain"; or test -n "$port"; or test $static_mode -eq 1
            echo "Caddyfile.local already exists — template options ignored." >&2
            echo "Use --force to regenerate it from the template." >&2
        end
        echo "Using existing $local_file"
    end

    # Present in either canonical (quoted) or legacy unquoted form counts.
    if grep -qxF -e $import_line -e "import $local_file" $master 2>/dev/null
        echo "Import already present in $master (no change)"
    else
        echo $import_line >> $master
        echo "Appended import to $master"
    end

    _nh_project_register $name $path

    echo ""
    if test $generate -eq 1
        echo "Next: edit $local_file, then run: nh caddy reload"
    else
        echo "Next: run: nh caddy reload"
    end
end

function _nh_caddy_remove
    set -l project ""
    set -l purge 0

    for arg in $argv
        switch $arg
            case --help -h
                _nh_caddy_help
                return 0
            case --purge
                set purge 1
            case '-*'
                echo "nh caddy remove: unknown option '$arg'" >&2
                return 1
            case '*'
                if test -n "$project"
                    echo "nh caddy remove: too many arguments" >&2
                    return 1
                end
                set project $arg
        end
    end

    set -l target (_nh_caddy_target $project)
    if test $status -ne 0
        return 1
    end

    set -l name (echo $target | cut -f1)
    set -l path (echo $target | cut -f2)
    set -l local_file "$path/Caddyfile.local"
    set -l master (_nh_caddy_master)

    if not test -f $master
        echo "Master Caddyfile not found: $master" >&2
        return 1
    end

    set -l import_line (_nh_caddy_import_line $local_file)
    if test $status -ne 0
        return 1
    end

    # Strip the import in either canonical (quoted) or legacy unquoted form.
    set -l legacy_line "import $local_file"
    if grep -qxF -e $import_line -e $legacy_line $master 2>/dev/null
        set -l tmp (mktemp)
        grep -vxF -e $import_line -e $legacy_line $master > $tmp
        mv $tmp $master
        echo "Removed import from $master"
    else
        echo "No import for $local_file found in $master"
    end

    if test $purge -eq 1
        if test -f $local_file
            rm $local_file
            echo "Deleted $local_file"
        end
        _nh_project_unregister $name
    end

    echo ""
    echo "Next: run: nh caddy reload"
end

# The Caddyfile.local paths imported by the master. Imports look like
# `import "/abs/path/Caddyfile.local"` (canonical, quoted) or
# `import /abs/path/Caddyfile.local` (legacy/hand-written).
function _nh_caddy_imports -a master
    grep -E '^import ("[^"]+/Caddyfile\.local"|[^[:space:]]+/Caddyfile\.local)$' $master 2>/dev/null | string replace -r '^import ' '' | string trim -c '"'
end

# What each site in one Caddyfile serves, as
# seq<TAB>block<TAB>site<TAB>route<TAB>target lines, in file order (seq).
# target is a port (from reverse_proxy, or a `to` line inside one), "file"
# (file_server), or "-" for a site with neither. route is the innermost
# handle/handle_path it sits in: its path or @matcher, "/" for a bare
# `handle {`, empty for none. block identifies the site block, so sites
# sharing one (`a.test, b.test {`) aren't a port clash. Only top-level site
# blocks count: snippets `(name) {` and the global options block `{` are
# skipped. Depth is counted per line after dropping comments, so
# placeholders like {path} (always balanced) don't matter.
function _nh_caddy_site_targets -a file
    awk -v file="$file" '
        function emit(t,   i) {
            for (i = 1; i <= nsites; i++) print ++seq "\t" file ":" block "\t" sites[i] "\t" route[hdepth] "\t" t
            served = 1
        }
        { line = $0; sub(/#.*/, "", line) }
        depth == 0 && line ~ /^[^[:space:]({].*\{[[:space:]]*$/ && line !~ /^import[[:space:]]/ {
            head = line; sub(/[[:space:]]*\{[[:space:]]*$/, "", head)
            n = split(head, names, /[[:space:]]*,[[:space:]]*|[[:space:]]+/)
            nsites = 0; for (i = 1; i <= n; i++) if (names[i] != "") sites[++nsites] = names[i]
            block = FNR; served = 0; hdepth = 0; route[0] = ""
        }
        depth >= 1 && nsites > 0 {
            if (line ~ /^[[:space:]]*(handle|handle_path)([[:space:]]+[^[:space:]{]+)?[[:space:]]*\{[[:space:]]*$/) {
                arg = line; sub(/^[[:space:]]*(handle|handle_path)[[:space:]]*/, "", arg); sub(/[[:space:]]*\{[[:space:]]*$/, "", arg)
                route[++hdepth] = (arg == "" ? "/" : arg); at[hdepth] = depth + 1
                # A marker row (no target), so routes list in the order they open.
                for (i = 1; i <= nsites; i++) print ++seq "\t" file ":" block "\t" sites[i] "\t" route[hdepth] "\t"
            }
            if (line ~ /(^|[[:space:]])(reverse_proxy|to)[[:space:]]/) {
                s = line; sub(/^[[:space:]]*(reverse_proxy|to)[[:space:]]+/, "", s)
                while (match(s, /:[0-9]+/)) { emit(substr(s, RSTART + 1, RLENGTH - 1)); s = substr(s, RSTART + RLENGTH) }
            }
            if (line ~ /(^|[[:space:]])file_server([[:space:]]|$)/) emit("file")
        }
        {
            depth += gsub(/\{/, "{", line) - gsub(/\}/, "}", line)
            while (hdepth > 0 && depth < at[hdepth]) hdepth--
            if (depth == 0 && nsites > 0) { if (!served) emit("-"); nsites = 0 }
        }
    ' $file
end

# Sites grouped by where they're defined: one header per imported project
# (alphabetical), then "caddy" for sites written into the master itself.
# Each site shows every port it sends to and "file" if it serves files; a
# port used by another site block gets a warning. --verbose adds each
# project's Caddyfile path and the routes under each site (paths and
# @matchers), each with its own ports.
function _nh_caddy_list
    set -l show_paths 0
    set -l verbose 0
    set -l only ""

    for arg in $argv
        switch $arg
            case --help -h
                _nh_caddy_help
                return 0
            case --verbose -v
                set verbose 1
                set show_paths 1
            case '-*'
                echo "nh caddy list: unknown option '$arg'" >&2
                return 1
            case '*'
                if test -n "$only"
                    echo "nh caddy list: too many arguments" >&2
                    return 1
                end
                # org/name works too: groups are named by the project folder.
                set only (basename -- $arg)
        end
    end

    set -l master (_nh_caddy_master)
    if not test -f $master
        echo "Master Caddyfile not found: $master" >&2
        return 1
    end

    # Rows: sortkey<TAB>group<TAB>path<TAB>seq<TAB>block<TAB>site<TAB>route<TAB>target.
    # The sort key puts the projects first (1) and caddy last (2). A missing
    # import gets block MISSING so it still shows, under its project.
    set -l rows
    set -l groups caddy
    if test -z "$only"; or test (string lower -- $only) = caddy
        set rows (_nh_caddy_site_targets $master | string replace -r '^' "2caddy\tcaddy\t$master\t")
    end
    for import in (_nh_caddy_imports $master)
        set -l group (basename (dirname $import))
        set -a groups $group
        if test -n "$only"; and test (string lower -- $only) != (string lower -- $group)
            continue
        end
        if test -f $import
            set -a rows (_nh_caddy_site_targets $import | string replace -r '^' "1$group\t$group\t$import\t")
        else
            set -a rows (printf '1%s\t%s\t%s\t0\tMISSING\t(missing file)\t\t' $group $group $import)
        end
    end

    if test (count $rows) -eq 0
        if test -n "$only"
            echo "nh caddy list: no project '$only' in $master" >&2
            echo "Projects: "(string join ', ' (printf '%s\n' $groups | sort -fu)) >&2
            return 1
        end
        echo "No sites in $master"
        return 0
    end

    # Clashes count every site, not just the filtered ones.
    set -l all_ports (begin
            _nh_caddy_site_targets $master
            for f in (_nh_caddy_imports $master)
                test -f $f; and _nh_caddy_site_targets $f
            end
        end | awk -F '\t' '$5 ~ /^[0-9]+$/ { print $5 "\t" $2 "\t" $3 }')

    begin
        printf 'PORT\t%s\n' $all_ports
        printf 'ROW\t%s\n' $rows | sort -t \t -f -k2,2 -k7,7 -k5,5n
    end | awk -F '\t' -v show_paths=$show_paths -v verbose=$verbose '
        # Which site blocks use each port, and a site name for each block.
        $1 == "PORT" {
            if (!(($2, $3) in seen)) { seen[$2, $3] = 1; users[$2] = users[$2] "\t" $3 }
            if (!(($2, $3, $4) in named)) { named[$2, $3, $4] = 1; owner[$2, $3] = owner[$2, $3] (owner[$2, $3] == "" ? "" : ", ") $4 }
            next
        }
        {
            n++; group[n] = $3; path[n] = $4; blk[n] = $6; site[n] = $7; route[n] = $8; tgt[n] = $9
            w = 2 + length($7); if (w > width) width = w
            if (verbose && $8 != "") { w = 4 + length($8); if (w > width) width = w }
        }
        # " (⚠ also x.test)" when another site block sends to the same port.
        function clash(p, b,   u, i, others) {
            split(users[p], u, "\t"); others = ""
            for (i in u) if (u[i] != "" && u[i] != b) others = others (others == "" ? "" : ", ") owner[p, u[i]]
            return others == "" ? "" : " (⚠ also " others ")"
        }
        # The targets of rows k..last (those with route r, or all if r is
        # the ALL marker): ports in numeric order, then "file"; "-" if none.
        function targets(k, last, r,   i, j, t, m, list, f, out, had) {
            m = 0; f = 0
            for (i = k; i <= last; i++) {
                if (r != "\001ALL" && route[i] != r) continue
                t = tgt[i]
                if (t == "file") f = 1
                else if (t ~ /^[0-9]+$/ && !(t in had)) { had[t] = 1; list[++m] = t }
            }
            for (i = 2; i <= m; i++) { t = list[i]; for (j = i - 1; j >= 1 && list[j] + 0 > t + 0; j--) list[j + 1] = list[j]; list[j + 1] = t }
            out = ""
            for (i = 1; i <= m; i++) out = out (out == "" ? "" : ", ") list[i] clash(list[i], blk[k])
            if (f) out = out (out == "" ? "" : ", ") "file"
            return out
        }
        function row(indent, label, value) {
            if (value == "") { print indent label; return }
            printf "%s%-" (width - length(indent)) "s   %s\n", indent, label, value
        }
        END {
            for (k = 1; k <= n; k = last + 1) {
                last = k
                while (last < n && group[last + 1] == group[k] && site[last + 1] == site[k]) last++
                if (group[k] != prev) {
                    if (prev != "") print ""
                    print (show_paths ? group[k] "  →  " path[k] : group[k])
                    prev = group[k]
                }
                if (blk[k] == "MISSING") { print "  (missing file)"; continue }

                # Routes in file order, if verbose and the site has any.
                nr = 0; delete listed
                if (verbose) for (i = k; i <= last; i++) if (route[i] != "" && !(route[i] in listed)) { listed[route[i]] = 1; routes[++nr] = route[i] }

                if (nr == 0) {
                    v = targets(k, last, "\001ALL")
                    row("  ", site[k], v == "" ? "-" : v)
                } else {
                    # Targets outside any handle stay on the site line.
                    row("  ", site[k], targets(k, last, ""))
                    for (i = 1; i <= nr; i++) row("    ", routes[i], targets(k, last, routes[i]))
                }
            }
        }'
end

function _nh_caddy_reload
    set -l master (_nh_caddy_master)

    if not command -q caddy
        echo "caddy not installed" >&2
        return 1
    end

    if not test -f $master
        echo "Master Caddyfile not found: $master" >&2
        return 1
    end

    # Force IPv4 admin address: macOS resolves `localhost` to `[::1]` first,
    # but Caddy's admin binds only to 127.0.0.1, causing "connection refused".
    caddy reload --config $master --address 127.0.0.1:2019
end
