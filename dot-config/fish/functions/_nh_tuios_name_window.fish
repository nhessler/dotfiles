# Name the tuios window this shell runs in, so the session rail shows the
# project instead of the program. An empty name clears it, and tuios falls
# back to the shell's title.
#
# A no-op outside tuios, so callers don't need to check. Targets this pane
# explicitly (TUIOS_PANE_ID) rather than whichever window has focus.

function _nh_tuios_name_window -a name
    set -q TUIOS_ENV; or return 0
    set -q TUIOS_PANE_ID; or return 0
    command -q tuios; or return 0

    tuios set-window -s "$TUIOS_SESSION" -w "$TUIOS_PANE_ID" --name "$name" >/dev/null 2>&1
end
