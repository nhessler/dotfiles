-- A fake multiplexer for tests: the adapter's interface (adapters/rex.lua)
-- over tables, with a clock the test moves (tick) and a file system in
-- memory. It records what it's asked to do: typed, out, errs, stopped.
local F = {}

function F.new()
  local f = {
    typed = {}, out = {}, errs = {}, stopped = nil,
    clock = 0, now = 1700000000, files = {}, dirs = {}, me = nil, rand = {},
    -- what components asked the panes and windows to do, in order:
    -- { op = "move" | "swap" | "zoom" | "split" | "float" | "set_float" |
    --   "close_float" | "write", ... } with the call's arguments
    ops = {},
    -- the session a nil session ID means: the caller's own
    home = nil,
    executable = {},
  }
  local sessions, panes, timers, handlers = {}, {}, {}, {}
  local function sid_of(sid) return sid or f.home end
  local function record(op) f.ops[#f.ops + 1] = op; return op end

  function f.add_session(id, name) sessions[#sessions + 1] = { id = id, name = name } end
  -- p: id, session, label, title, app, state, screen (styled), text
  -- (plain); records (program status records, overriding app and state),
  -- columns, cwd, fg (the foreground program, fish by default) and
  -- ancestors (its ancestors' names), ports (numbers); on_write(p, data)
  -- runs on every write.
  function f.add_pane(p) panes[#panes + 1] = p; return p end
  function f.pane(id) for _, p in ipairs(panes) do if p.id == id then return p end end end
  function f.remove_pane(id)
    for i, p in ipairs(panes) do if p.id == id then table.remove(panes, i); return end end
  end

  function f.sessions() return sessions end
  function f.panes(sid)
    sid = sid_of(sid)
    local out = {}
    for _, p in ipairs(panes) do
      if p.session == sid then out[#out + 1] = { id = p.id, session = p.session, label = p.label or "shell" } end
    end
    return out
  end
  -- A closed pane, like one that runs no agent, has no records.
  function f.status(p)
    local q = f.pane(p.id)
    if q and q.records then return q.records end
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
  function f.size(p) return (f.pane(p.id) or {}).columns end
  function f.cwd(p) return (f.pane(p.id) or {}).cwd end
  function f.process(p)
    local q = f.pane(p.id) or {}
    local anc = {}
    for _, name in ipairs(q.ancestors or {}) do anc[#anc + 1] = { name = name } end
    return { foreground = { name = q.fg or "fish", cwd = q.cwd }, ancestors = anc }
  end
  function f.ports(p)
    local out = {}
    for _, n in ipairs((f.pane(p.id) or {}).ports or {}) do out[#out + 1] = { port = n } end
    return out
  end
  function f.write(p, data)
    local q = f.pane(p.id)
    record{ op = "write", pane = p.id, data = data }
    if q and q.on_write then q.on_write(q, data) end
    return true
  end

  -- w: id, session, active, focused, panes (tiled, in tree order, as
  -- { id, rect }), zoomed, floats ({ id, state, panes = { { id, label } } }).
  -- focus and show are recorded in focused and shown.
  local windows = {}
  f.focused, f.shown = {}, {}
  function f.add_window(w) windows[#windows + 1] = w; return w end
  function f.windows(sid)
    sid = sid_of(sid)
    local out = { list = {} }
    for _, s in ipairs(sessions) do if s.id == sid then out.name = s.name end end
    for _, w in ipairs(windows) do
      if w.session == sid then
        out.list[#out.list + 1] = { id = w.id, focused = w.focused, tiled = w.panes or {},
          zoomed = w.zoomed, floats = w.floats or {} }
        if w.active then out.active = w.id end
      end
    end
    return out
  end
  function f.move(sid, id, anchor, direction, side, ratio)
    record{ op = "move", session = sid, id = id, anchor = anchor, direction = direction, side = side, ratio = ratio }
  end
  function f.swap(sid, a, b) record{ op = "swap", session = sid, a = a, b = b } end
  function f.zoom(sid, id, on)
    record{ op = "zoom", session = sid, id = id, on = on }
    for _, w in ipairs(windows) do if w.zoomed == id and not on then w.zoomed = nil end end
  end
  -- A split makes a pane (new1, new2 ...) at a prompt in the given folder,
  -- unless split_err says why it can't.
  local made = 0
  function f.split(sid, anchor, o)
    if f.split_err then return nil, f.split_err end
    made = made + 1
    local id = "new" .. made
    record{ op = "split", session = sid, anchor = anchor, label = o.label, cwd = o.cwd, focus = o.focus, id = id }
    f.add_pane{ id = id, session = sid_of(sid), label = o.label, cwd = o.cwd }
    return id
  end
  function f.float(sid, bounds, o)
    record{ op = "float", session = sid, bounds = bounds, label = o.label, cwd = o.cwd,
      command = o.command, env = o.env }
    return true
  end
  function f.set_float(sid, layer, state, focus)
    record{ op = "set_float", session = sid, layer = layer, state = state, focus = focus }
    for _, w in ipairs(windows) do
      for _, fl in ipairs(w.floats or {}) do if fl.id == layer then fl.state = state end end
    end
  end
  function f.close_float(sid, layer) record{ op = "close_float", session = sid, layer = layer } end
  -- The ops of one kind, in order.
  function f.ops_of(kind)
    local out = {}
    for _, o in ipairs(f.ops) do if o.op == kind then out[#out + 1] = o end end
    return out
  end
  function f.focus(sid, block) f.focused[#f.focused + 1] = { session = sid, block = block }; return true end
  function f.show(sid, client, near)
    if f.no_app then return nil, "no Rex app is connected" end
    f.shown[#f.shown + 1] = { session = sid, client = client, near = near }
    return true
  end
  -- Making a session (made1, made2 ...) gives it one pane (its ID with
  -- "-shell") in dir, unless create_err says why it can't.
  local sessions_made = 0
  function f.create(name, dir)
    if f.create_err then return nil, f.create_err end
    sessions_made = sessions_made + 1
    local id = "made" .. sessions_made
    record{ op = "create", name = name, dir = dir, id = id }
    f.add_session(id, name)
    f.add_pane{ id = id .. "-shell", session = id, cwd = dir }
    f.add_window{ id = id .. "-window", session = id, active = true,
      panes = { { id = id .. "-shell", rect = { 0, 0, 1, 1 } } } }
    return id
  end

  local function add_timer(s, fn, every)
    local t = { at = f.clock + s, every = every and s, fn = fn }
    function t:cancel() self.cancelled = true end
    timers[#timers + 1] = t
    return t
  end
  function f.every(s, fn) return add_timer(s, fn, true) end
  function f.after(s, fn) return add_timer(s, fn, false) end
  -- Events: on adds a handler, fire calls them with { session, pane }.
  function f.on(what, fn)
    handlers[what] = handlers[what] or {}
    table.insert(handlers[what], fn)
  end
  function f.fire(what, ev)
    for _, fn in ipairs(handlers[what] or {}) do
      if f.stopped == nil then fn(ev) end
    end
  end
  function f.handlers(what) return #(handlers[what] or {}) end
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
    exists = function(path) return f.files[path] ~= nil or f.dirs[path] ~= nil end,
    executable = function(path) return f.files[path] ~= nil and f.executable[path] == true end,
    mkdir = function(dir) f.dirs[dir] = true end,
    remove = function(path) f.files[path] = nil end,
    lock = function(path) if f.dirs[path] then return false end; f.dirs[path] = true; return true end,
    unlock = function(path) f.dirs[path] = nil end,
  }
  return f
end

return F
