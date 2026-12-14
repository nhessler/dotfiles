-- seshi mail's store: one file per message under $XDG_STATE_HOME/seshi/mail,
-- named by its ID. A file is "key: value" lines, a blank line, then the
-- body. Beside it: ID.reply (the answer, the same shape) and ID.wait (when
-- the asker last checked in, so a reply knows whether anyone is waiting).
local M = {}

M.defaults = {
  max_bytes  = 8192,  -- the longest message or reply
  per_minute = 30,    -- messages one pane may send in a minute
  keep_days  = 7,     -- older mail is deleted
  waiting    = 10,    -- seconds since the asker checked in that still count as waiting
  stale_lock = 60,    -- seconds after which a typing lock is taken over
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

-- Every message, deleting any past keep_days.
function M.all(mux)
  local out, old = {}, mux.time() - M.defaults.keep_days * 86400
  for _, name in ipairs(mux.fs.list(dir(mux))) do
    if name:match("^%x%x%x%x$") then
      local msg = M.get(mux, name)
      if msg and (msg.created or 0) < old then
        for _, suffix in ipairs{ "", ".reply", ".wait" } do mux.fs.remove(path(mux, name .. suffix)) end
      elseif msg then
        out[#out + 1] = msg
      end
    end
  end
  return out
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
