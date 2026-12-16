# nh projects subcommand
#
# Lists projects under ~/Projects/<org>/<name>, plus registered projects that
# live outside that tree (e.g. an Obsidian vault under ~/Library).
#
#   nh projects [list]                 List all (bare `projects` defaults to list)
#   nh projects list -o|--org <org>    Only that org, printed as <name>
#   nh projects list --no-org          Only registered projects outside ~/Projects
#   nh projects list --paths           Include full filesystem paths
#   nh projects open [project]         Open a project's session in Rex or tuios
#                                      (top-level alias: nh open)
#
# The bare org positional (`nh projects nhessler`) was retired 2026-08-25 in
# favour of --org: a positional that silently changed the output shape meant
# re-reading the help to remember which form you were in.

function _nh_projects_help
    echo "Usage: nh projects [list] [options]"
    echo ""
    echo "List projects under ~/Projects/<org>/<name>, plus registered projects"
    echo "that live outside that tree."
    echo ""
    echo "Commands:"
    echo "  list                 List projects (the default — bare 'nh projects' runs it)"
    echo "  open [project]       Open a project's session in Rex or tuios (alias: nh open)"
    echo "  help                 Show this help message"
    echo ""
    echo "Options:"
    echo "  -o, --org <org>      Only projects under that org (prints bare <name>)"
    echo "      --no-org         Only registered projects outside ~/Projects"
    echo "      --paths          Include full filesystem paths (tab-separated)"
    echo "  -h, --help           Show this help message"
end

# Registry entries whose path is NOT ~/Projects/<org>/<name>. The filesystem
# scan can't see these, so without this they'd be invisible to `nh projects`
# and — because caddy completions feed off it — untab-completable too.
# Echoes "name<TAB>path" per entry.
function _nh_projects_external
    set -l registry (_nh_project_registry_file)
    if not test -f $registry
        return 0
    end

    set -l projects_root "$HOME/Projects"
    if test -d $projects_root
        set projects_root (realpath $projects_root)
    end

    for line in (cat $registry)
        set -l name (string replace -r '=.*$' '' -- $line)
        set -l path (string replace -r '^[^=]+=' '' -- $line)
        if test -z "$name"; or test -z "$path"
            continue
        end
        # Two levels up from <org>/<name> is the projects root.
        set -l grandparent (dirname (dirname "$path"))
        if test "$grandparent" != "$projects_root"
            echo "$name"\t"$path"
        end
    end
end

function _nh_projects
    if test (count $argv) -eq 0
        _nh_projects_list
        return $status
    end

    switch $argv[1]
        case list ls
            _nh_projects_list $argv[2..-1]
        case open
            _nh_projects_open $argv[2..-1]
        case help -h --help
            _nh_projects_help
        case '-*'
            # Flags with no explicit verb — bare `nh projects --paths` still lists.
            _nh_projects_list $argv
        case '*'
            echo "nh projects: unknown command '$argv[1]'" >&2
            echo "The bare org argument was retired — use: nh projects list --org $argv[1]" >&2
            return 1
    end
end

function _nh_projects_list
    set -l show_paths 0
    set -l org ""
    set -l no_org 0

    set -l i 1
    while test $i -le (count $argv)
        set -l arg $argv[$i]
        switch $arg
            case --help -h
                _nh_projects_help
                return 0
            case --paths
                set show_paths 1
            case -o --org
                set i (math $i + 1)
                if test $i -gt (count $argv)
                    echo "nh projects: --org requires an org name" >&2
                    return 1
                end
                set org $argv[$i]
            case --no-org
                set no_org 1
            case '-*'
                echo "nh projects list: unknown option '$arg'" >&2
                return 1
            case '*'
                echo "nh projects: unexpected argument '$arg'" >&2
                echo "The bare org argument was retired — use: nh projects list --org $arg" >&2
                return 1
        end
        set i (math $i + 1)
    end

    if test -n "$org"; and test $no_org -eq 1
        echo "nh projects: --org and --no-org are mutually exclusive" >&2
        return 1
    end

    # --no-org reads the registry only, so it works even without a Projects root.
    if test $no_org -eq 1
        begin
            for entry in (_nh_projects_external)
                set -l name (echo $entry | cut -f1)
                if test $show_paths -eq 1
                    echo $entry
                else
                    echo $name
                end
            end
        end | sort
        return 0
    end

    set -l projects_root "$HOME/Projects"
    if not test -d $projects_root
        echo "Projects root not found: $projects_root" >&2
        return 1
    end

    if test -n "$org"
        set -l org_dir "$projects_root/$org"
        if not test -d $org_dir
            echo "Org '$org' not found at $org_dir" >&2
            return 1
        end

        for proj in $org_dir/*/
            set -l name (basename $proj)
            if test $show_paths -eq 1
                echo "$name"\t(string trim --chars=/ -r $proj)
            else
                echo $name
            end
        end | sort
        return 0
    end

    begin
        for org_dir in $projects_root/*/
            set -l org_name (basename $org_dir)
            for proj in $org_dir/*/
                set -l proj_name (basename $proj)
                if test $show_paths -eq 1
                    echo "$org_name/$proj_name"\t(string trim --chars=/ -r $proj)
                else
                    echo "$org_name/$proj_name"
                end
            end
        end
        # Registered-but-elsewhere projects have no org segment to print.
        for entry in (_nh_projects_external)
            set -l name (echo $entry | cut -f1)
            if test $show_paths -eq 1
                echo $entry
            else
                echo $name
            end
        end
    end | sort
end

# nh projects open [project] — open a project's session, creating it if
# needed. With no project: the one this folder is in, else a picker (most
# recent session first). Inside Rex it switches the app (Remote Control must
# be on); inside tuios it switches the current window in place (tuios 0.9.0's
# switch-session); anywhere else it attaches to tuios.
#
# The engine is seshi's open (~/.config/seshi/open) inside Rex, which
# shares its picker with Rex's leader s, and tsesh (~/.config/tsesh)
# anywhere else, which also backs tuios's leader s (picker) and leader l
# (last session).
# Session names: "org › repo" for ~/Projects, the registered name otherwise.
function _nh_projects_open
    set -l project
    for arg in $argv
        switch $arg
            case -h --help
                echo "Usage: nh projects open [project]   (alias: nh open)"
                echo ""
                echo "Open a project's session, creating it if needed: in Rex"
                echo "inside Rex, otherwise in tuios."
                echo "With no project: the one this folder is in, else a picker."
                echo "Takes the names 'nh projects' prints, or a bare repo name."
                return 0
            case '-*'
                echo "nh projects open: unknown option '$arg'" >&2
                return 1
            case '*'
                if test -n "$project"
                    echo "nh projects open: takes one project, got '$project' and '$arg'" >&2
                    return 1
                end
                set project $arg
        end
    end

    set -l engine ~/.config/tsesh/tsesh
    set -l mux (_nh_mux)
    if test "$mux" = rex
        set engine ~/.config/seshi/open
    end
    if not test -x $engine
        echo "nh projects open: not found: $engine" >&2
        return 1
    end

    if test -z "$project"
        $engine
        return $status
    end

    set -l path (_nh_project_resolve $project); or return 1
    $engine $path
end
