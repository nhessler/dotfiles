# Rex

Rex keeps its look in the app's own settings, not in `init.lua`, so a new
machine needs these applied once. With Remote Control on (Settings > General),
run them from a Rex terminal, where `rex` is on PATH. `rex client ls` lists the
app's client label (`matcha` here); pass it with `-C`.

```sh
C=matcha
rex do -C $C client.theme.import path="$HOME/.config/rex/themes/Monokai Classic"
rex do -C $C client.setting.interface.appearance.scheme value=dark
rex do -C $C client.setting.themes.dark.palette value="Monokai Classic"
rex do -C $C client.setting.interface.appearance.tint value=true
rex do -C $C client.setting.interface.appearance.style value=classic
rex do -C $C client.setting.terminal.typography.font value="MesloLGMDZ Nerd Font Mono"
rex do -C $C client.setting.terminal.typography.size value=13
rex do -C $C client.setting.interface.active_panes.active_border value=true
rex do -C $C client.setting.interface.active_panes.active_border_color value=text
rex do -C $C client.setting.interface.active_panes.active_border_opacity value=100
rex do -C $C client.setting.interface.inactive_panes.content_opacity value=100
```

Why these:

- **Monokai Classic** isn't built into Rex. `themes/Monokai Classic` is
  Ghostty's copy, as `ghostty +show-config` resolves it.
- **Always dark**, because Ghostty uses one theme whatever macOS's appearance
  is. On `auto`, Rex switches to its light theme in light mode.
- **Font and size** match Ghostty (13 is Ghostty's default).
- **White highlight at full strength** (`text`, the terminal's text color)
  around the focused pane, so it stands out more than the orange accent
  (`blue` in Monokai Classic) that tuios uses. 100 is past the top of the
  opacity range, so Rex takes its maximum.
- **No dimming** of unfocused panes, as in tuios.
