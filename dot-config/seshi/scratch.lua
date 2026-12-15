-- seshi scratch: a floating shell labeled "scratch", one per session, made
-- on first use in the focused pane's folder. Leader g shows and focuses it,
-- and hides it (minimized, still running) when it already has focus; it
-- also hides when it loses focus (the watcher calls hide_unfocused).
local layout = require("layout")
local M = {}

M.defaults = {
  bounds = { 0.1, 0.1, 0.8, 0.8 },  -- x, y, width, height, as shares of the window
}

-- Leader g, pressed in pane from.
function M.toggle(mux, sid, from)
  local fl, p = layout.find_float(mux, sid, "scratch")
  if not fl then
    local dir = from and mux.cwd({ id = from, session = sid })
    return mux.float(sid, M.defaults.bounds, { label = "scratch", cwd = dir })
  elseif fl.state ~= "minimized" and p.id == from then
    mux.set_float(sid, fl.id, "minimized")
  else
    mux.set_float(sid, fl.id, "normal", true)
  end
  return true
end

-- Minimize a window's scratch float when shown but not focused.
function M.hide_unfocused(mux, sid, window)
  for _, fl in ipairs(window.floats or {}) do
    if fl.state ~= "minimized" then
      for _, p in ipairs(fl.panes) do
        if p.label == "scratch" and p.id ~= window.focused then
          mux.set_float(sid, fl.id, "minimized")
        end
      end
    end
  end
end

return M
