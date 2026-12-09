# Which terminal multiplexer this shell runs in: prints `tuios` or `rex`, or
# nothing (and returns 1) outside both.
#
# tuios wins when both are set. A tuios pane inside a Rex terminal inherits
# REX_BLOCK from Rex, but only a tuios pane gets TUIOS_ENV.

function _nh_mux
    if set -q TUIOS_ENV
        echo tuios
    else if set -q REX_BLOCK
        echo rex
    else
        return 1
    end
end
