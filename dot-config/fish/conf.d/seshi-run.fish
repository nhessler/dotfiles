# seshi jobs on Rex: tell Rex when a job typed into this shell finishes, and
# how. `seshi run` (~/.config/seshi/jobs.lua) writes this pane's file under
# ~/.local/state/seshi/run/ (the run's number, then the command), types the
# command and waits. When that command runs, this reports it over OSC 7501
# (Rex's program status) as the record `seshi-run`: working while it runs
# (the pane shows as working in Rex), or for a server, idle "run <n>
# started"; then idle "run <n> exited <status>". Any other command reports
# nothing.
if status is-interactive; and set -q REX_BLOCK; and not set -q TUIOS_ENV
    set -l state $HOME/.local/state
    set -q XDG_STATE_HOME; and set state $XDG_STATE_HOME
    set -g __seshi_run_file $state/seshi/run/(string replace 'block:' '' -- $REX_BLOCK)

    # Messages are base64 of one line with no control characters, not even
    # a trailing newline: Rex drops a report whose message has one.
    function __seshi_run_report -a state text
        set -l line (string replace -ra '[[:cntrl:]]' ' ' -- $text | string sub -l 200)
        set -l msg (printf '%s' "$line" | base64 | string join '')
        printf '\e]7501;state=%s:id=seshi-run:app=fish:msg=%s\e\\' $state $msg
    end

    function __seshi_run_start --on-event fish_preexec
        if not test -f $__seshi_run_file
            # Someone else's command: clear the last run's finish, which Rex
            # doesn't always drop by itself.
            if set -q __seshi_run_reported
                printf '\e]7501;state=clear:id=seshi-run\e\\'
                set -e __seshi_run_reported
            end
            return
        end
        set -l body (string collect < $__seshi_run_file)
        set -l run (string match -r '^[0-9]+' -- $body)
        set -l cmd (string replace -r '^[0-9]+( server)?\n' '' -- $body | string collect)
        test "$argv[1]" = "$cmd"; or return
        rm -f $__seshi_run_file
        set -g __seshi_run $run
        # A server runs all day: report it as started, not working.
        if string match -qr '^[0-9]+ server\n' -- $body
            __seshi_run_report idle "run $run started: $cmd"
        else
            __seshi_run_report working $cmd
        end
    end

    function __seshi_run_end --on-event fish_postexec
        set -l code $status
        set -q __seshi_run; or return
        __seshi_run_report idle "run $__seshi_run exited $code"
        set -e __seshi_run
        set -g __seshi_run_reported 1
    end
end
