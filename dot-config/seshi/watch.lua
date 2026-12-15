-- seshi's watcher: everything driven by events (rex do watch.lua --all).
-- Event handlers only run in a script like this, never in Rex's init.lua,
-- so init.lua starts this each time the server loads the config; see the
-- end of init.lua. It logs to ~/Library/Logs/seshi-watch.log.
--
-- After a session's view or a terminal's size changes, it waits a moment, so
-- a burst of changes (making a pane and focusing it) is looked at once when
-- it has settled, then tends every window of that session. And every half
-- second it delivers the notes agents leave each other (mail.lua's courier).

-- A script's connection can only call into sessions it's attached to (Rex
-- 1.0); this attaches it to all of them without joining any.
rex.call("session.attach_all", { event_scope = "session" })

local layout = require("layout")

-- Scratch hides when it loses focus: minimize a visible floating scratch
-- pane that isn't its window's focused block.
local function hide_unfocused_scratch(session_id, w)
  for _, layer in ipairs(w.layers or {}) do
    if layer.kind == "floating" and layer.state ~= "minimized" then
      for _, b in ipairs(layer.blocks or {}) do
        if b.label == "scratch" and b.block_id ~= w.focused_block_id then
          rex.session.set_layer_state{
            session_id = session_id, layer_id = layer.layer_id, state = "minimized",
          }
        end
      end
    end
  end
end

local function tend(session_id)
  local view = rex.session.view{ session_id = session_id }
  for _, w in ipairs(view and view.windows or {}) do
    hide_unfocused_scratch(session_id, w)
    -- Master-stack layout; see layout.lua.
    local ok, err = pcall(layout.tend, session_id, w, view.active_window_id)
    if not ok then print("layout: " .. tostring(err)) end
  end
end

local pending = {}
local function soon(ctx)
  local sid = ctx.session_id
  if not sid then return end
  if pending[sid] then pending[sid]:cancel() end
  pending[sid] = rex.after(0.15, function()
    pending[sid] = nil
    tend(sid)
  end)
end

rex.on("session_view_changed", soon)
-- The window's width changing resizes its terminals but not the view.
rex.on("terminal.size_changed", soon)

-- Mail: deliver the notes agents leave each other (mail.lua's courier),
-- through the Rex adapter. Its errors are logged, once until they change,
-- and never stop the watcher.
local mail = require("mail")
local mux = require("adapters.rex").new(rex)
local last_err
local function log_once(e)
  if e ~= last_err then last_err = e; print("mail: " .. e) end
end
mux.on_error = log_once
local deliver = mail.courier(mux)
rex.every(mail.defaults.poll, function()
  local ok, err = pcall(deliver)
  if ok then last_err = nil else log_once(tostring(err)) end
end)

-- Look at every session once now, so each window's layout has a memory
-- (which pane is the master) before its first change.
for _, s in ipairs((rex.call("session.list", {}) or {}).sessions or {}) do
  tend(s.session_id)
end
