-- seshi's watcher: everything driven by events (rex do watch.lua --all).
-- Event handlers only run in a script like this, never in Rex's init.lua,
-- so init.lua starts this each time the server loads the config; see the
-- end of init.lua. It logs to ~/Library/Logs/seshi-watch.log.
--
-- After a session's view or a terminal's size changes, it waits a moment, so
-- a burst of changes (making a pane and focusing it) is looked at once when
-- it has settled, then tends every window of that session: its layout, and
-- hiding scratch when it's lost focus. Scratch's focus it follows at once,
-- to put focus back the moment scratch's shell exits. And every half
-- second it delivers the notes agents leave each other (mail.lua's
-- courier).
--
-- Like every component, it reaches Rex only through the adapter. Its errors
-- are logged, once until they change, and never stop it.
local layout = require("layout")
local scratch = require("scratch")
local mail = require("mail")
local mux = require("adapters.rex").new(rex)

local last_err
local function log_once(e)
  if e ~= last_err then last_err = e; print(e) end
end
mux.on_error = log_once

local function tend(sid)
  local ws = mux.windows(sid)
  for _, w in ipairs(ws.list) do
    scratch.hide_unfocused(mux, sid, w)
    local ok, err = pcall(layout.tend, mux, sid, w, ws.active)
    if not ok then log_once("layout: " .. tostring(err)) end
  end
end

local pending = {}
local function soon(ev)
  local sid = ev.session
  if not sid then return end
  if pending[sid] then pending[sid]:cancel() end
  pending[sid] = mux.after(0.15, function()
    pending[sid] = nil
    tend(sid)
  end)
end

local function follow(sid)
  for _, w in ipairs(mux.windows(sid).list) do scratch.follow(mux, sid, w) end
end

mux.on("view", function(ev)
  if ev.session then follow(ev.session) end
  soon(ev)
end)
-- The window's width changing resizes its terminals but not the view.
mux.on("size", soon)

local deliver = mail.courier(mux)
mux.every(mail.defaults.poll, function()
  local ok, err = pcall(deliver)
  if ok then last_err = nil else log_once("mail: " .. tostring(err)) end
end)

-- Look at every session once now, so each window's layout has a memory
-- (which pane is the master) before its first change. Listing them
-- attaches the watcher to every session.
for _, s in ipairs(mux.sessions()) do
  follow(s.id)
  tend(s.id)
end
