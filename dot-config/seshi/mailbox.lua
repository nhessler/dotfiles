-- seshi mail's store: one file per message under $XDG_STATE_HOME/seshi/mail,
-- named by its ID. A file is "key: value" lines, a blank line, then the
-- body. Beside it: ID.reply (the answer, the same shape), ID.wait (when
-- the asker last checked in, so a reply knows whether anyone is waiting)
-- and ID.seen (when Nathan viewed it on the board). Each is its own file,
-- so a writer never overwrites another's change. swept holds when the
-- last sweep ran, and new is there when a note has been left since the
-- watcher last looked.
local M = {}

M.defaults = {
  max_bytes   = 8192,   -- the longest message or reply
  per_minute  = 30,     -- messages one pane may send in a minute
  keep_days   = 7,      -- days mail is kept after Nathan viewed it; mail he hasn't is kept
  sweep_every = 86400,  -- seconds between sweeps (see sweep)
  waiting     = 10,     -- seconds since the asker checked in that still count as waiting
  stale_lock  = 60,     -- seconds after which a typing lock is taken over
}

local KEYS = { "id", "kind", "state", "created", "from", "from_title", "from_harness",
  "from_session", "to", "to_title", "to_session" }

local function dir(mux) return mux.state_dir() .. "/mail" end
local function path(mux, name) return dir(mux) .. "/" .. name end

-- Text from an agent, made safe to print: no escape sequences or other
-- control characters (tabs and newlines stay), and no invisible or
-- direction-changing characters.
function M.clean(s)
  s = tostring(s or ""):gsub("\r\n", "\n"):gsub("\r", "\n")
  s = s:gsub("[%z\1-\8\11-\31\127]", "")
  s = s:gsub("\194[\128-\159]", "")          -- C1 controls
  s = s:gsub("\226\128[\139-\143]", "")      -- U+200B..200F: zero-width, direction marks
  s = s:gsub("\226\128[\168-\174]", "")      -- U+2028..202E: separators, embeddings
  s = s:gsub("\226\129[\160-\175]", "")      -- U+2060..206F: joiners, isolates
  s = s:gsub("\239\187\191", "")             -- U+FEFF
  return s
end

-- Each line behind a bar, so the text reads as quoted data and can't pass
-- for seshi's own lines around it.
function M.fence(s)
  local out = {}
  for line in (s .. "\n"):gmatch("([^\n]*)\n") do out[#out + 1] = "│ " .. line end
  if #out > 1 and out[#out] == "│ " then out[#out] = nil end
  return table.concat(out, "\n")
end

function M.encode(msg)
  local lines = {}
  for _, k in ipairs(KEYS) do
    if msg[k] ~= nil then lines[#lines + 1] = k .. ": " .. tostring(msg[k]):gsub("\n", " ") end
  end
  return table.concat(lines, "\n") .. "\n\n" .. (msg.body or "")
end

function M.decode(text)
  if not text then return nil end
  local head, body = text:match("^(.-)\n\n(.*)$")
  if not head then head, body = text, "" end
  local msg = { body = body }
  for line in (head .. "\n"):gmatch("([^\n]*)\n") do
    local k, v = line:match("^([%w_]+): (.*)$")
    if k then msg[k] = v end
  end
  msg.created = tonumber(msg.created)
  return msg
end

function M.new_id(mux)
  mux.fs.mkdir(dir(mux))
  for _ = 1, 100 do
    local id = string.format("%04x", mux.random(65536) - 1)
    if not mux.fs.read(path(mux, id)) then return id end
  end
  error("couldn't find a free mail ID")
end

function M.put(mux, msg) mux.fs.mkdir(dir(mux)); mux.fs.write(path(mux, msg.id), M.encode(msg)) end
function M.get(mux, id)
  if not tostring(id):match("^%x%x%x%x$") then return nil end
  return M.decode(mux.fs.read(path(mux, id)))
end
function M.set_state(mux, id, state)
  local msg = M.get(mux, id)
  if msg then msg.state = state; M.put(mux, msg) end
end

function M.put_reply(mux, id, reply) mux.fs.write(path(mux, id .. ".reply"), M.encode(reply)) end
function M.get_reply(mux, id) return M.decode(mux.fs.read(path(mux, id .. ".reply"))) end

-- The asker checks in while it waits.
function M.beat(mux, id) mux.fs.write(path(mux, id .. ".wait"), tostring(mux.time())) end
function M.waiting(mux, id)
  local t = tonumber(mux.fs.read(path(mux, id .. ".wait")) or "")
  return t ~= nil and mux.time() - t <= M.defaults.waiting
end
function M.done_waiting(mux, id) mux.fs.remove(path(mux, id .. ".wait")) end

-- When Nathan viewed a message on the board, if he has; and noting that
-- he just did (the first time only).
function M.seen_at(mux, id) return tonumber(mux.fs.read(path(mux, id .. ".seen")) or "") end
function M.mark_seen(mux, id)
  if not M.seen_at(mux, id) then mux.fs.write(path(mux, id .. ".seen"), tostring(mux.time())) end
end

-- The sweep runs at most once every sweep_every seconds, the first time
-- mail is listed after that (an ask, or the board). It deletes mail Nathan
-- viewed more than keep_days ago, with its reply and notes, and typing
-- locks left behind by an ask killed while it typed. Mail he hasn't viewed
-- stays.
function M.sweep(mux)
  local d, now, stamp = M.defaults, mux.time(), path(mux, "swept")
  if now - (tonumber(mux.fs.read(stamp) or "") or 0) < d.sweep_every then return end
  mux.fs.mkdir(dir(mux))
  mux.fs.write(stamp, tostring(now))
  local old = now - d.keep_days * 86400
  for _, name in ipairs(mux.fs.list(dir(mux))) do
    local seen = name:match("^%x%x%x%x$") and M.seen_at(mux, name)
    if seen and seen < old then
      for _, suffix in ipairs{ "", ".reply", ".wait", ".seen" } do mux.fs.remove(path(mux, name .. suffix)) end
    end
  end
  for _, name in ipairs(mux.fs.list(mux.state_dir())) do
    local short = name:match("^lock%-(%w+)%.at$")
    if short then
      local p = mux.state_dir() .. "/lock-" .. short
      if now - (tonumber(mux.fs.read(p .. ".at") or "") or 0) > d.stale_lock then
        mux.fs.unlock(p)
        mux.fs.remove(p .. ".at")
      end
    end
  end
end

-- Every message, after the sweep if one is due.
function M.all(mux)
  M.sweep(mux)
  local out = {}
  for _, name in ipairs(mux.fs.list(dir(mux))) do
    local msg = name:match("^%x%x%x%x$") and M.get(mux, name)
    if msg then out[#out + 1] = msg end
  end
  return out
end

-- A new note: seshi mail note flags it, and the watcher takes the flag,
-- then lists the mail (so a note flagged meanwhile is listed next time).
function M.flag_new(mux) mux.fs.write(path(mux, "new"), tostring(mux.time())) end
function M.take_new(mux)
  if not mux.fs.read(path(mux, "new")) then return false end
  mux.fs.remove(path(mux, "new"))
  return true
end

-- Only one message is typed into a pane at a time.
local function lock_path(mux, pane_id) return mux.state_dir() .. "/lock-" .. pane_id:sub(-6) end
function M.lock(mux, pane_id)
  local p = lock_path(mux, pane_id)
  mux.fs.mkdir(mux.state_dir())
  if mux.fs.lock(p) then mux.fs.write(p .. ".at", tostring(mux.time())); return true end
  local at = tonumber(mux.fs.read(p .. ".at") or "") or 0
  if mux.time() - at > M.defaults.stale_lock then
    mux.fs.unlock(p)
    if mux.fs.lock(p) then mux.fs.write(p .. ".at", tostring(mux.time())); return true end
  end
  return false
end
function M.unlock(mux, pane_id)
  local p = lock_path(mux, pane_id)
  mux.fs.remove(p .. ".at")
  mux.fs.unlock(p)
end

return M
