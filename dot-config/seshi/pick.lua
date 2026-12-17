-- seshi pick: switching sessions. Every switch made by a key (leader s, l,
-- n and p) notes the session you're leaving and the pane you were on, most
-- recent first. From that record, leader l returns to the session you were
-- in last, the picker lists sessions most recent first, and a switch lands
-- on the pane you left, or on the master of the session's active window
-- when there's no such pane.
--
-- Rex keeps no recency for sessions, and its own focus history counts the
-- panes that scripts and agents focus too, so seshi keeps its own. Nathan
-- only switches by keys, so a switch made any other way can go unnoted.
local layout = require("layout")
local agents = require("agents")
local M = {}

M.defaults = {
  keep = 50,   -- sessions remembered
}

local function path(mux) return mux.state_dir() .. "/visits" end

-- The record, most recent first: { session, block, at } for each session
-- left. One line each in the file: session, block and time, tab-separated.
function M.visits(mux)
  local out = {}
  for line in (mux.fs.read(path(mux)) or ""):gmatch("[^\n]+") do
    local s, b, t = line:match("^([^\t]+)\t([^\t]*)\t(%d*)$")
    if s then out[#out + 1] = { session = s, block = b ~= "" and b or nil, at = tonumber(t) } end
  end
  return out
end

-- Note leaving session sid from pane block.
function M.leave(mux, sid, block)
  local lines = { sid .. "\t" .. (block or "") .. "\t" .. mux.time() }
  for _, v in ipairs(M.visits(mux)) do
    if v.session ~= sid and #lines < M.defaults.keep then
      lines[#lines + 1] = v.session .. "\t" .. (v.block or "") .. "\t" .. (v.at or "")
    end
  end
  mux.fs.mkdir(mux.state_dir())
  mux.fs.write(path(mux), table.concat(lines, "\n") .. "\n")
end

-- The pane to land on in session sid: the one you left it from while it's
-- still tiled there, else the master of its active window (by layout's
-- shapes), else that window's first pane. Nil when it has no tiled pane.
function M.landing(mux, sid)
  local ws = mux.windows(sid)
  local left
  for _, v in ipairs(M.visits(mux)) do
    if v.session == sid then left = v.block; break end
  end
  if left then
    for _, w in ipairs(ws.list) do
      for _, p in ipairs(w.tiled) do
        if p.id == left then return left end
      end
    end
  end
  for _, w in ipairs(ws.list) do
    if w.id == ws.active and #w.tiled > 0 then
      local order = layout.order(w.tiled)
      return order and order[1] or w.tiled[1].id
    end
  end
end

-- Where you are: the pane you're leaving (the caller's, unless a front end
-- says) and its session. Nil when no session holds it.
local function here(mux, from)
  from = from or mux.caller()
  for _, s in ipairs(mux.sessions()) do
    for _, p in ipairs(mux.panes(s.id)) do
      if p.id == from then return { session = s.id, block = from } end
    end
  end
end

-- pane: land on this pane rather than the one landing picks, and focus it
-- even when it's in the session you're in.
local function go(mux, from, target, client, pane)
  if from and from.session == target.id then
    if pane then mux.focus(target.id, pane) end
    return 0
  end
  if from then M.leave(mux, from.session, from.block) end
  local land = pane or M.landing(mux, target.id)
  if land then mux.focus(target.id, land) end
  local ok, err = mux.show(target.id, client, from and from.session)
  if not ok then return 1, "couldn't show " .. target.name .. ": " .. tostring(err) end
  return 0
end

-- Each returns an exit code and, on failure, why. opts: from (the pane
-- being left), client (the app to switch) and, for go, dir.

-- Go to a session, by its ID or name, or to a pane, by its ID: the session
-- holding it, landing on that pane (the mail board goes to agents so).
-- With dir, a session named name that isn't there yet is made, with one
-- shell in dir (the session picker opens projects so).
function M.go(mux, name, opts)
  local sessions = mux.sessions()
  for _, s in ipairs(sessions) do
    if s.id == name or s.name == name then return go(mux, here(mux, opts.from), s, opts.client) end
  end
  for _, s in ipairs(sessions) do
    for _, p in ipairs(mux.panes(s.id)) do
      if p.id == name then return go(mux, here(mux, opts.from), s, opts.client, name) end
    end
  end
  if not opts.dir then return 1, "there's no session or pane " .. name end
  local id, err = mux.create(name, opts.dir)
  if not id then return 1, "couldn't make session " .. name .. ": " .. tostring(err) end
  return go(mux, here(mux, opts.from), { id = id, name = name }, opts.client)
end

-- The name of the session holding pane from (the caller's by default), or
-- nil.
function M.here(mux, from)
  local h = here(mux, from)
  if not h then return nil end
  for _, s in ipairs(mux.sessions()) do
    if s.id == h.session then return s.name end
  end
end

-- Go back to the session you left most recently, other than this one.
function M.back(mux, opts)
  local from = here(mux, opts.from)
  if not from then return 1, "can't tell which session you're in" end
  local live = {}
  for _, s in ipairs(mux.sessions()) do live[s.id] = s end
  for _, v in ipairs(M.visits(mux)) do
    if v.session ~= from.session and live[v.session] then
      return go(mux, from, live[v.session], opts.client)
    end
  end
  return 1, "no session to go back to yet"
end

-- Go to the next (step 1) or previous (-1) session in the multiplexer's
-- order, wrapping around.
function M.step(mux, step, opts)
  local from = here(mux, opts.from)
  if not from then return 1, "can't tell which session you're in" end
  local list = mux.sessions()
  for i, s in ipairs(list) do
    if s.id == from.session then
      return go(mux, from, list[(i - 1 + step) % #list + 1], opts.client)
    end
  end
  return 1, "can't tell which session you're in"
end

-- Each session's status: the most urgent of its agents' states.
local RANK = { blocked = 3, error = 3, idle = 2, done = 2, working = 1 }
local NAME = { [3] = "need", [2] = "wait", [1] = "work", [0] = "none" }

-- Every session as { id, name, status }: the ones you left, most recent
-- first, then the rest in the multiplexer's order. status is need (an
-- agent blocked on its person, or errored), wait (idle or done), work, or
-- none.
function M.list(mux)
  local worst = {}
  for _, a in ipairs(agents.list(mux)) do
    local n, sid = RANK[a.state] or 0, a.pane.session
    if n > (worst[sid] or 0) then worst[sid] = n end
  end
  local sessions, by, seen, out = mux.sessions(), {}, {}, {}
  for _, s in ipairs(sessions) do by[s.id] = s end
  local function add(s)
    if s and not seen[s.id] then
      seen[s.id] = true
      out[#out + 1] = { id = s.id, name = s.name, status = NAME[worst[s.id] or 0] }
    end
  end
  for _, v in ipairs(M.visits(mux)) do add(by[v.session]) end
  for _, s in ipairs(sessions) do add(s) end
  return out
end

return M
