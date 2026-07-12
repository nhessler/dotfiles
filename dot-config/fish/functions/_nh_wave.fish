# nh wave subcommand — Elgato Wave XLR / Wave Link helpers.
#
#   nh wave leds [--show]   Set Wave XLR LED colors (Monokai) and restart Wave Link
#   nh wave fix             Reinstall Wave Link after a self-update blows it away
#
# All helpers are bundled here (not split into per-function files) because
# they're only ever called from _nh_wave, which autoloads this file first.

function _nh_wave
    set -l subcmd $argv[1]
    set -l args $argv[2..-1]

    switch "$subcmd"
        case leds
            _nh_wave_leds $args
        case fix reinstall
            _nh_wave_fix $args
        case help -h --help ''
            _nh_wave_help
        case '*'
            echo "nh wave: unknown command '$subcmd'" >&2
            echo ""
            _nh_wave_help
            return 1
    end
end

function _nh_wave_help
    echo "Usage: nh wave <command> [options]"
    echo ""
    echo "Elgato Wave XLR / Wave Link helpers."
    echo ""
    echo "Commands:"
    echo "  leds [--show]   Set Wave XLR LED colors (Monokai) and restart Wave Link"
    echo "  fix             Reinstall Wave Link (recover after a self-update removes it)"
    echo "  help            Show this help message"
end

# nh wave leds
#
# Sets the Wave XLR LED indicator colors to the Monokai palette (to match the
# Ghostty "Monokai Classic" theme) by patching Wave Link 3's config.json, then
# restarting Wave Link so it pushes the colors to hardware.
#
# Why the quit/patch/relaunch dance: Wave Link 3.x loses the LED colors on
# reboot/reconnect (a known persistence bug). The colors live in config.json
# but only reach the device on app launch, and Wave Link rewrites the file on
# exit — so we must edit while it's closed, then relaunch. Run this whenever
# the ring resets to default.
function _nh_wave_leds
    # Monokai palette — general = blue/cyan #66D9EF, mute = pink #F92672,
    # gain reduction (clipguard) = orange #FD971F. RGB as {red green blue}.
    #
    # The config splits "general" into three dial-mode keys (microphone,
    # headphone, mix), but Wave Link's UI exposes them as a single color —
    # so distinguishing them would be invisible. We drive all three from one
    # col_general constant on purpose (collapsed, not an oversight).
    set -l col_general 102 217 239
    set -l col_mute 249 38 114
    set -l col_gain 253 151 31

    set -l config "$HOME/Library/Application Support/com.elgato.WaveLink3/config.json"
    set -l app "Elgato Wave Link"
    set -l engine WaveLinkMacOS

    if contains -- --help $argv; or contains -- -h $argv
        echo "Usage: nh wave leds [--show]"
        echo ""
        echo "Set the Wave XLR LED colors to the Monokai palette and restart"
        echo "Wave Link so they take effect on the hardware."
        echo ""
        echo "Options:"
        echo "  --show    Print the current LED colors and exit (no changes)"
        echo ""
        echo "Colors applied:"
        echo "  general (mic/headphone/mix)  $col_general[1],$col_general[2],$col_general[3]  (Monokai blue #66D9EF)"
        echo "  mute                         $col_mute[1],$col_mute[2],$col_mute[3]  (Monokai pink #F92672)"
        echo "  gain reduction               $col_gain[1],$col_gain[2],$col_gain[3]  (Monokai orange #FD971F)"
        echo ""
        echo "Config: $config"
        echo "Backups: "(_nh_state_dir)"/wave-leds/"
        return 0
    end

    if not command -q jq
        echo "nh wave leds: jq is required but not installed" >&2
        return 1
    end

    if not test -f $config
        echo "nh wave leds: Wave Link config not found:" >&2
        echo "  $config" >&2
        echo "Is Wave Link 3 installed? (try: nh wave fix)" >&2
        return 1
    end

    # --show: print current colors, change nothing.
    if contains -- --show $argv
        echo "Current Wave XLR LED colors:"
        for slot in microphone headphone mix mute clipGuardGainReduction
            set -l rgb (jq -r ".devices[] | select(.name==\"Wave XLR\").features.xlrLedColors.$slot | .red, .green, .blue" $config 2>/dev/null)
            if test (count $rgb) -eq 3
                printf "  %-24s %s,%s,%s\n" $slot $rgb[1] $rgb[2] $rgb[3]
            else
                printf "  %-24s (not set)\n" $slot
            end
        end
        return 0
    end

    # Confirm the Wave XLR is present in the config before touching anything.
    if not jq -e '.devices[] | select(.name=="Wave XLR")' $config >/dev/null 2>&1
        echo "nh wave leds: no 'Wave XLR' device in the Wave Link config" >&2
        echo "Connect the Wave XLR and open Wave Link once so it's registered." >&2
        return 1
    end

    # Back up the current config (timestamped) before editing.
    set -l backup_dir (_nh_state_dir)/wave-leds
    mkdir -p $backup_dir
    set -l backup "$backup_dir/config-"(date +%Y%m%d-%H%M%S)".json"
    cp $config $backup

    # Quit Wave Link cleanly so it doesn't clobber our edit on exit.
    if pgrep -qi $engine
        echo "Quitting $app..."
        osascript -e "tell application \"$app\" to quit" 2>/dev/null
        set -l waited 0
        while pgrep -qi $engine; and test $waited -lt 10
            sleep 1
            set waited (math $waited + 1)
        end
        if pgrep -qi $engine
            echo "nh wave leds: $app did not quit after 10s; aborting" >&2
            echo "(config unchanged; backup at $backup)" >&2
            return 1
        end
    end

    # Patch the five LED color slots. Write to a temp file and only replace the
    # live config once jq succeeds and produced non-empty output.
    set -l filter "(.devices[] | select(.name==\"Wave XLR\").features.xlrLedColors) |= (
      .microphone = {red:$col_general[1],green:$col_general[2],blue:$col_general[3]} |
      .headphone  = {red:$col_general[1],green:$col_general[2],blue:$col_general[3]} |
      .mix        = {red:$col_general[1],green:$col_general[2],blue:$col_general[3]} |
      .mute       = {red:$col_mute[1],green:$col_mute[2],blue:$col_mute[3]} |
      .clipGuardGainReduction = {red:$col_gain[1],green:$col_gain[2],blue:$col_gain[3]}
    )"

    set -l tmp (mktemp)
    if jq $filter $config >$tmp 2>/dev/null; and test -s $tmp
        mv $tmp $config
    else
        rm -f $tmp
        echo "nh wave leds: jq patch failed; config unchanged (backup at $backup)" >&2
        return 1
    end

    echo "Set Wave XLR LED colors (Monokai):"
    echo "  general  $col_general[1],$col_general[2],$col_general[3]   mute  $col_mute[1],$col_mute[2],$col_mute[3]   gain  $col_gain[1],$col_gain[2],$col_gain[3]"

    open -a $app
    echo "Relaunched $app — colors will apply once it finishes loading."
end

# nh wave fix
#
# Reinstall Wave Link via Homebrew. The elgato-wave-link cask is auto_updates
# (the app self-updates), and its updater occasionally removes the old app
# without cleanly landing the new one — brew reinstall restores it. Settings
# and LED colors are untouched (they live in ~/Library/Application Support,
# not the .app bundle).
function _nh_wave_fix
    if contains -- --help $argv; or contains -- -h $argv
        echo "Usage: nh wave fix"
        echo ""
        echo "Reinstall Elgato Wave Link via Homebrew — recovers the app after a"
        echo "self-update removes it without reinstalling. Your settings and LED"
        echo "colors are preserved (stored in Application Support, not the .app)."
        return 0
    end

    if not command -q brew
        echo "nh wave fix: Homebrew (brew) is required but not installed" >&2
        return 1
    end

    echo "Reinstalling elgato-wave-link..."
    brew reinstall elgato-wave-link
    or return $status

    echo ""
    echo "Done. If the LED ring reset, run: nh wave leds"
end
