-- seshi's Rex adapter: the only code that talks to Rex (README rule 1).
-- Components get the table new() returns -- "mux" -- and the fake in
-- test/fake.lua stands in for it under tests, so keep the two in step.
--
-- A pane is { id = block ID, session = session ID, label = ... }.
local A = {}

local term = "com.superlogical.terminal"

function A.new(rex)
  local m = {}

  -- A script's connection can only call into sessions it's attached to
  -- (Rex 1.0); mail reaches agents in every session.
  rex.call("session.attach_all", { event_scope = "session" })

  local function bcall(p, method, a)
    a = a or {}
    a.session_id, a.block_id = p.session, p.id
    return rex.block.call(term, method, a)
  end

  function m.sessions()
    local out = {}
    for _, s in ipairs((rex.call("session.list", {}) or {}).sessions or {}) do
      out[#out + 1] = { id = s.session_id, name = s.label or s.name or s.session_id }
    end
    return out
  end

  function m.panes(session_id)
    local out = {}
    local r = rex.call("session.list_blocks", { session_id = session_id }) or {}
    for _, b in ipairs(r.blocks or {}) do
      if b.creator_name == term then
        out[#out + 1] = { id = b.block_id, session = session_id, label = b.label }
      end
    end
    return out
  end

  function m.status(p) local r = bcall(p, "program_status"); return r and r.records or {} end
  function m.title(p) local r = bcall(p, "title"); return r and r.title end
  -- The screen and scrollback: styled (escape sequences kept) or plain.
  function m.screen(p, styled)
    local r = bcall(p, "format", { format = styled and "vt" or "text" })
    return r and r.content or ""
  end
  -- Type text as a bracketed paste, then Enter a moment later, as a person
  -- pasting would.
  function m.paste(p, text)
    local _, err = bcall(p, "write", { data = "\27[200~" .. text .. "\27[201~" })
    if err then return nil, err end
    return true
  end
  function m.enter(p) bcall(p, "write", { data = "\r" }) end

  -- The pane the command was run from.
  function m.caller() return rex.block_id or os.getenv("REX_BLOCK") end

  -- Rex prints a timer's error and carries on, and a script whose last
  -- timer dies ends with 0; fail loudly instead.
  local function guard(fn)
    return function(...)
      local ok, err = pcall(fn, ...)
      if not ok then io.stderr:write("seshi: " .. tostring(err) .. "\n"); rex.stop(1) end
    end
  end
  function m.every(s, fn) return rex.every(s, guard(fn)) end
  function m.after(s, fn) return rex.after(s, guard(fn)) end
  function m.stop(code) rex.stop(code) end
  function m.time() return os.time() end
  function m.print(s) print(s) end
  function m.err(s) io.stderr:write(s, "\n") end
  math.randomseed(os.time())
  function m.random(n) return math.random(n) end

  local home = os.getenv("HOME")
  function m.state_dir() return (os.getenv("XDG_STATE_HOME") or (home .. "/.local/state")) .. "/seshi" end

  m.fs = {
    read = function(path)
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
    mkdir = function(dir) rex.exec{ "mkdir", "-p", dir } end,
    remove = function(path) os.remove(path) end,
    -- mkdir is atomic: only one caller gets the lock.
    lock = function(path) local r = rex.exec{ "mkdir", path }; return r and r.ok or false end,
    unlock = function(path) rex.exec{ "rmdir", path } end,
  }

  return m
end

return A
