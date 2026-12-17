-- seshi scratch: a floating shell labeled "scratch", one per session, made
-- on first use in the focused pane's folder. Leader g shows and focuses it,
-- and hides it (minimized, still running) when it already has focus; it
-- also hides when it loses focus (the watcher calls hide_unfocused).
--
-- Hiding a focused float lets the multiplexer hand focus to a pane of its
-- choosing (Rex picks the session's last), so leader g puts focus back on
-- the pane scratch was shown from first, or if that's gone, on the
-- layout's master.
local layout = require("layout")
local M = {}

M.defaults = {
  bounds = { 0.1, 0.1, 0.8, 0.8 },  -- x, y, width, height, as shares of the window
}

-- The pane scratch was last shown from, per session (key "" for the
-- caller's own). It lives as long as the keys' Lua does, until the config
-- is reloaded; forget() clears it, for tests.
local shown_from = {}
function M.forget() shown_from = {} end

local function has_pane(mux, sid, id)
  for _, p in ipairs(mux.panes(sid)) do
    if p.id == id then return true end
  end
end

-- Leader g, pressed in pane from.
function M.toggle(mux, sid, from)
  local key = sid or ""
  local fl, p = layout.find_float(mux, sid, "scratch")
  if fl and fl.state ~= "minimized" and p.id == from then
    local back = shown_from[key]
    if back and back ~= p.id and has_pane(mux, sid, back) then
      mux.focus(sid, back)
    else
      layout.focus_master(mux, sid)
    end
    mux.set_float(sid, fl.id, "minimized")
    return true
  end
  shown_from[key] = from
  if not fl then
    local dir = from and mux.cwd({ id = from, session = sid })
    return mux.float(sid, M.defaults.bounds, { label = "scratch", cwd = dir })
  end
  mux.set_float(sid, fl.id, "normal", true)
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

-- What the watcher saw last, per window: whether scratch had focus, and
-- the tiled pane focused before it. forget_seen() clears it, for tests.
local seen = {}
function M.forget_seen() seen = {} end

-- The watcher, at once on every change to a window's view (no settling
-- pause, so the multiplexer's pick shows as briefly as can be): scratch's
-- shell exiting (or leader x in it) closes its float while it has focus,
-- and nothing of seshi's runs then to put focus back, so this does, on the
-- tiled pane focused before scratch. Hiding scratch is hide_unfocused's,
-- after the pause: while scratch is being shown, focus can sit elsewhere
-- for a moment.
function M.follow(mux, sid, window)
  local s = seen[window.id] or {}
  seen[window.id] = s
  local p
  for _, fl in ipairs(window.floats or {}) do
    for _, q in ipairs(fl.panes) do
      if q.label == "scratch" then p = q end
    end
  end
  local tiled = {}
  for _, q in ipairs(window.tiled or {}) do tiled[q.id] = true end

  if not p and s.had_focus and s.before and tiled[s.before] and window.focused ~= s.before then
    mux.focus(sid, s.before)
  elseif window.focused and tiled[window.focused] then
    s.before = window.focused
  end
  s.had_focus = p ~= nil and window.focused == p.id
end

return M
