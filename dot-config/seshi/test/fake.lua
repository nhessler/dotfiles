-- A fake multiplexer for tests: the adapter's interface (adapters/rex.lua)
-- over tables, with a clock the test moves (tick) and a file system in
-- memory. It records what it's asked to do: typed, out, errs, stopped.
local F = {}

function F.new()
  local f = {
    typed = {}, out = {}, errs = {}, stopped = nil,
    clock = 0, now = 1700000000, files = {}, dirs = {}, me = nil, rand = {},
  }
  local sessions, panes, timers = {}, {}, {}

  function f.add_session(id, name) sessions[#sessions + 1] = { id = id, name = name } end
  -- p: id, session, label, title, app, state, screen (styled), text (plain)
  function f.add_pane(p) panes[#panes + 1] = p; return p end
  function f.pane(id) for _, p in ipairs(panes) do if p.id == id then return p end end end
  function f.remove_pane(id)
    for i, p in ipairs(panes) do if p.id == id then table.remove(panes, i); return end end
  end

  function f.sessions() return sessions end
  function f.panes(sid)
    local out = {}
    for _, p in ipairs(panes) do
      if p.session == sid then out[#out + 1] = { id = p.id, session = p.session, label = p.label or "shell" } end
    end
    return out
  end
  -- A closed pane, like one that runs no agent, has no records.
  function f.status(p)
    local q = f.pane(p.id)
    if not (q and q.app) then return {} end
    return { { app = q.app, effective_app = q.app, state = q.state or "idle" } }
  end
  function f.title(p) return (f.pane(p.id) or {}).title end
  function f.screen(p, styled) local q = f.pane(p.id) or {}; return (styled and q.screen or q.text) or "" end
  function f.paste(p, text)
    local q = f.pane(p.id)
    q.pasted = (q.pasted or "") .. text
    return true
  end
  function f.enter(p)
    local q = f.pane(p.id)
    f.typed[#f.typed + 1] = { pane = p.id, text = q.pasted }
    q.pasted = nil
    if q.on_enter then q.on_enter(q) end
  end
  function f.caller() return f.me end

  -- w: id, session, active, focused, panes (tiled, in tree order, as
  -- { id, rect }). focus and show are recorded in focused and shown.
  local windows = {}
  f.focused, f.shown = {}, {}
  function f.add_window(w) windows[#windows + 1] = w; return w end
  function f.windows(sid)
    local out = { list = {} }
    for _, w in ipairs(windows) do
      if w.session == sid then
        out.list[#out.list + 1] = { id = w.id, focused = w.focused, tiled = w.panes or {} }
        if w.active then out.active = w.id end
      end
    end
    return out
  end
  function f.focus(sid, block) f.focused[#f.focused + 1] = { session = sid, block = block }; return true end
  function f.show(sid, client)
    if f.no_app then return nil, "no Rex app is connected" end
    f.shown[#f.shown + 1] = { session = sid, client = client }
    return true
  end

  local function add_timer(s, fn, every)
    local t = { at = f.clock + s, every = every and s, fn = fn }
    function t:cancel() self.cancelled = true end
    timers[#timers + 1] = t
    return t
  end
  function f.every(s, fn) return add_timer(s, fn, true) end
  function f.after(s, fn) return add_timer(s, fn, false) end
  function f.stop(code) if f.stopped == nil then f.stopped = code end end
  function f.time() return f.now + math.floor(f.clock) end
  function f.print(s) f.out[#f.out + 1] = s end
  function f.err(s) f.errs[#f.errs + 1] = s end
  function f.random(n) return table.remove(f.rand, 1) or 1 end
  function f.state_dir() return "/state/seshi" end

  -- Move the clock on in 0.1s steps, running the timers that come due,
  -- until the time is up or something stops the script.
  function f.tick(seconds)
    local stop_at = f.clock + seconds - 1e-9
    while f.clock < stop_at and f.stopped == nil do
      f.clock = f.clock + 0.1
      for _, t in ipairs(timers) do
        if not t.cancelled and f.stopped == nil and t.at <= f.clock + 1e-9 then
          t.fn()
          if t.every then t.at = t.at + t.every else t.cancelled = true end
        end
      end
    end
  end

  local function parent(path) return path:match("^(.*)/[^/]*$") end
  f.fs = {
    read = function(path) return f.files[path] end,
    write = function(path, data) f.files[path] = data end,
    list = function(dir)
      local out = {}
      for path in pairs(f.files) do
        if parent(path) == dir then out[#out + 1] = path:sub(#dir + 2) end
      end
      table.sort(out)
      return out
    end,
    mkdir = function(dir) f.dirs[dir] = true end,
    remove = function(path) f.files[path] = nil end,
    lock = function(path) if f.dirs[path] then return false end; f.dirs[path] = true; return true end,
    unlock = function(path) f.dirs[path] = nil end,
  }
  return f
end

return F
