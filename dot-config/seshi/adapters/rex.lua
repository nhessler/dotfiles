-- seshi's Rex adapter: the only code that talks to Rex (README rule 1).
-- Components get the table new() returns -- "mux" -- and the fake in
-- test/fake.lua stands in for it under tests, so keep the two in step.
--
-- A pane is { id = block ID, session = session ID, label = ... }. A session
-- ID of nil means the caller's own session: the pane a `rex do` script was
-- run from, or the one a key was pressed in.
--
-- It works from a `rex do` script (seshi's command, the watcher) and from
-- Rex's init.lua (the keys). init.lua runs in the server with a bare
-- environment, so the adapter brings what it lacks: rex's own folder on the
-- PATH of a command it starts in a float.
local A = {}

local term = "com.superlogical.terminal"

-- Where Rex keeps the server's own rex, which isn't on the server's PATH.
A.REX_DIR = os.getenv("HOME") .. "/Library/Application Support/com.superlogical.rex"
  .. "/RexServer/Versions/Current/Rex Server.app/Contents/MacOS"
-- What a command started without a shell gets: rex, then the usual tools
-- (jq, fzf, zoxide).
A.TOOLS_PATH = A.REX_DIR .. ":/opt/homebrew/bin:/usr/bin:/bin:/usr/sbin:/sbin"

local EVENTS = {
  view   = "session_view_changed",            -- a session's panes or focus changed
  size   = "terminal.size_changed",           -- a terminal's size changed
  status = "terminal.program_status_changed", -- a pane's program status changed
  ports  = "terminal.ports_changed",          -- a pane's listening ports changed
}

function A.new(rex)
  local m = {}

  -- A script's connection can only call into the sessions it's attached
  -- to (Rex 1.0), so the first look at every session attaches to them all.
  -- Not before: attached so, a script gets no block events, and jobs waits
  -- on those for its own session.
  local attached
  local function attach_all()
    if attached then return end
    rex.call("session.attach_all", { event_scope = "session" })
    attached = true
  end

  local function sargs(sid, a)
    a = a or {}
    a.session_id = sid
    return a
  end
  local function bcall(p, method, a)
    a = a or {}
    a.session_id, a.block_id = p.session, p.id
    return rex.block.call(term, method, a)
  end

  function m.sessions()
    attach_all()
    local out = {}
    for _, s in ipairs((rex.call("session.list", {}) or {}).sessions or {}) do
      out[#out + 1] = { id = s.session_id, name = s.label or s.name or s.session_id }
    end
    return out
  end

  function m.panes(sid)
    local out = {}
    local r = rex.session.list_blocks(sargs(sid)) or {}
    for _, b in ipairs(r.blocks or {}) do
      if b.creator_name == term then
        out[#out + 1] = { id = b.block_id, session = sid, label = b.label }
      end
    end
    return out
  end

  -- A session's windows, as { active = window ID, name = the session's
  -- name, list = { { id, focused, tiled, zoomed, floats } } }: tiled is the
  -- window's tiled panes in tree order as { id, rect }, where rect is
  -- { x, y, w, h } in fractions of the window; zoomed is the zoomed tiled
  -- pane, if any; floats are its floating layers as { id, state, panes },
  -- with state "normal" or "minimized" and panes as { id, label }.
  local function leaves(node, out)
    if node and node.block_id then
      out[#out + 1] = { id = node.block_id, rect = node.rect }
    elseif node and node.split then
      leaves(node.split.before, out)
      leaves(node.split.after, out)
    end
    return out
  end
  function m.windows(sid)
    local v = rex.session.view(sargs(sid)) or {}
    local out = { active = v.active_window_id, name = v.label, list = {} }
    for _, w in ipairs(v.windows or {}) do
      local tiled, floats = {}, {}
      for _, layer in ipairs(w.layers or {}) do
        if layer.kind == "tiled" then
          tiled = leaves(layer.layout, {})
        elseif layer.kind == "floating" then
          local panes = {}
          for _, b in ipairs(layer.blocks or {}) do panes[#panes + 1] = { id = b.block_id, label = b.label } end
          -- Rex leaves state out for a normal layer.
          floats[#floats + 1] = { id = layer.layer_id, state = layer.state or "normal", panes = panes }
        end
      end
      out.list[#out.list + 1] = { id = w.window_id, focused = w.focused_block_id, tiled = tiled,
        zoomed = w.tiled_zoomed_block_id, floats = floats }
    end
    return out
  end

  -- Focus a pane, on the server; the app shows it once it shows that
  -- session.
  function m.focus(sid, block_id)
    return rex.session.focus_block(sargs(sid, { block_id = block_id }))
  end
  -- Make a session named name, with one shell pane in folder dir. Its ID,
  -- or nil and why.
  function m.create(name, dir)
    local ok, r = pcall(rex.call, "session.create", { label = name, initial_windows = {
      { layout = { block = { flavor = term .. ".shell", options = { cwd = dir } } } } } })
    if not ok then return nil, tostring(r) end
    if not (r and r.session_id) then return nil, "Rex made no session" end
    return r.session_id
  end
  -- Show a session in the app: the client given, else the app showing
  -- session near (the one being left), else the first app.
  function m.show(sid, client, near)
    if not client then
      local r = rex.call("client.list", { kinds = { "app" } }) or {}
      local apps = r.clients or {}
      for _, c in ipairs(apps) do
        for _, s in ipairs(c.session_ids or {}) do
          if near and s == near and not client then client = c.client_id end
        end
      end
      client = client or (apps[1] and apps[1].client_id)
    end
    if not client then return nil, "no Rex app is connected" end
    return rex.call("client.perform", { client_id = client, action = "session.select",
      args = { session_id = sid } })
  end

  -- Panes in a window. Directions and sides are Rex's: move puts id beside
  -- anchor, "horizontal" or "vertical", "before" or "after" it, taking ratio
  -- of the space they share.
  function m.move(sid, id, anchor, direction, side, ratio)
    rex.session.move_block(sargs(sid, { block_id = id, anchor_block_id = anchor,
      direction = direction, side = side, ratio = ratio }))
  end
  function m.swap(sid, a, b) rex.session.swap_blocks(sargs(sid, { block_id = a, other_block_id = b })) end
  function m.zoom(sid, id, on) rex.session.zoom_block(sargs(sid, { block_id = id, zoom = on })) end

  -- A new shell pane to the right of anchor, as { label, cwd, focus }.
  -- Its ID, or nil and why.
  function m.split(sid, anchor, o)
    local spec = { flavor = term .. ".shell", label = o.label }
    if o.cwd then spec.options = { cwd = o.cwd } end
    local made, err = rex.session.new_split(sargs(sid, { anchor_id = anchor, direction = "horizontal",
      side = "after", focus = o.focus or false, layout = { block = spec } }))
    if err or not (made and made.block_ids) then return nil, tostring(err or "Rex made no pane") end
    return made.block_ids[1]
  end

  -- A floating pane at bounds ({ x, y, w, h } in fractions of the window),
  -- as { label, cwd, command, env }: a shell, or with command, that alone
  -- (no shell, no login banner) on the tools' PATH. It takes focus.
  function m.float(sid, bounds, o)
    local options = { cwd = o.cwd }
    if o.command then
      options.shell, options.login, options.command = "none", false, o.command
      options.env = { PATH = A.TOOLS_PATH, LANG = "en_US.UTF-8" }
      for k, v in pairs(o.env or {}) do options.env[k] = v end
    end
    local spec = { flavor = term .. ".shell", label = o.label }
    if next(options) then spec.options = options end
    local _, err = rex.session.new_layer(sargs(sid, { bounds = bounds, layout = { block = spec }, focus = true }))
    if err then return nil, tostring(err) end
    return true
  end
  -- A floating layer's state: "minimized", or "normal" (focus to focus it).
  function m.set_float(sid, layer, state, focus)
    rex.session.set_layer_state(sargs(sid, { layer_id = layer, state = state, focus = focus }))
  end
  function m.close_float(sid, layer) rex.session.close_layer(sargs(sid, { layer_id = layer })) end

  function m.status(p) local r = bcall(p, "program_status"); return r and r.records or {} end
  function m.title(p) local r = bcall(p, "title"); return r and r.title end
  -- The screen and scrollback: styled (escape sequences kept) or plain.
  function m.screen(p, styled)
    local r = bcall(p, "format", { format = styled and "vt" or "text" })
    return r and r.content or ""
  end
  -- The terminal's size in columns and rows, or nil.
  function m.size(p)
    local ok, r = pcall(bcall, p, "size")
    if ok and r and r.columns then return r.columns, r.rows end
  end
  -- The folder its shell reports, or nil.
  function m.cwd(p)
    local r = p.id and bcall(p, "pwd")
    if not (r and r.pwd) then return nil end
    -- pwd is a URL such as file://host/Users/nathan/x%20y
    local path = r.pwd:gsub("^file://[^/]*", "")
    return (path:gsub("%%(%x%x)", function(h) return string.char(tonumber(h, 16)) end))
  end
  -- Its processes: { foreground = { name, cwd }, ancestors = { { name } } },
  -- the ancestors being the foreground's, up to the pane's own shell.
  function m.process(p) return bcall(p, "process") or {} end
  -- The ports programs in it listen on, as { { port } }.
  function m.ports(p) local r = bcall(p, "ports"); return r and r.ports or {} end
  -- Type text as a bracketed paste, then Enter a moment later, as a person
  -- pasting would.
  function m.paste(p, text)
    local _, err = bcall(p, "write", { data = "\27[200~" .. text .. "\27[201~" })
    if err then return nil, err end
    return true
  end
  function m.enter(p) bcall(p, "write", { data = "\r" }) end
  -- Raw bytes, as keys: "\3" is Ctrl-C, "\27" Esc.
  function m.write(p, data)
    local _, err = bcall(p, "write", { data = data })
    if err then return nil, tostring(err) end
    return true
  end

  -- The pane the command was run from.
  function m.caller() return rex.block_id or os.getenv("REX_BLOCK") end

  -- Rex prints a timer's error and carries on, and a script whose last
  -- timer dies ends with 0; fail loudly instead. The watcher, which must
  -- keep going, sets on_error to log it, and jobs to clean up first.
  local function guard(fn)
    return function(...)
      local ok, err = pcall(fn, ...)
      if ok then return end
      if m.on_error then return m.on_error(tostring(err)) end
      io.stderr:write("seshi: " .. tostring(err) .. "\n")
      rex.stop(1)
    end
  end
  function m.every(s, fn) return rex.every(s, guard(fn)) end
  function m.after(s, fn) return rex.after(s, guard(fn)) end
  -- Events, by the names in EVENTS; fn gets { session, pane }. A script
  -- can only add handlers while it loads.
  function m.on(what, fn)
    local name = assert(EVENTS[what], "no such event: " .. tostring(what))
    rex.on(name, guard(function(ev, ctx)
      ev, ctx = ev or {}, ctx or {}
      fn({ session = ctx.session_id or ev.session_id, pane = ctx.block_id or ev.block_id })
    end))
  end
  function m.stop(code) rex.stop(code) end
  function m.time() return os.time() end
  function m.print(s) print(s) end
  function m.err(s) io.stderr:write(s, "\n") end
  math.randomseed(os.time())
  function m.random(n) return math.random(n) end

  local home = os.getenv("HOME")
  function m.state_dir() return (os.getenv("XDG_STATE_HOME") or (home .. "/.local/state")) .. "/seshi" end

  local function ok(argv) local r = rex.exec(argv); return r and r.ok or false end
  m.fs = {
    -- Through cat where there's no io (Rex's init.lua).
    read = function(path)
      if not io then
        local r = rex.exec{ "cat", path }
        return r and r.ok and r.stdout or nil
      end
      local f = io.open(path, "r")
      if not f then return nil end
      local s = f:read("*a")
      f:close()
      return s
    end,
    -- Written whole and renamed into place, so a reader never sees half.
    write = function(path, data)
      local tmp = path .. ".tmp"
      local f = assert(io.open(tmp, "w"))
      f:write(data)
      f:close()
      assert(os.rename(tmp, path))
    end,
    list = function(dir)
      local out = {}
      local r = rex.exec{ "ls", "-1", dir }
      for name in ((r and r.ok and r.stdout) or ""):gmatch("[^\n]+") do out[#out + 1] = name end
      return out
    end,
    exists = function(path) return ok{ "test", "-e", path } end,
    -- A file that can run (not a folder).
    executable = function(path) return ok{ "sh", "-c", 'test -f "$1" && test -x "$1"', "sh", path } end,
    mkdir = function(dir) rex.exec{ "mkdir", "-p", dir } end,
    remove = function(path) os.remove(path) end,
    -- mkdir is atomic: only one caller gets the lock.
    lock = function(path) return ok{ "mkdir", path } end,
    unlock = function(path) rex.exec{ "rmdir", path } end,
  }

  return m
end

return A
