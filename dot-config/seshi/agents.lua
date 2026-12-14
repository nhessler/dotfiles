-- seshi agents: the panes running agents, across every session, with
-- which harness each one is and its state.
local harness = require("harness")
local M = {}

-- Rex's short block ID: the last six hex digits.
function M.short(id) return (id or ""):sub(-6) end

function M.list(mux)
  local out = {}
  for _, s in ipairs(mux.sessions()) do
    for _, p in ipairs(mux.panes(s.id)) do
      local recs = mux.status(p)
      local h = harness.find(recs)
      if h then
        out[#out + 1] = {
          pane = p, id = p.id, short = M.short(p.id), label = p.label,
          session_name = s.name, title = mux.title(p) or "",
          harness = h, state = harness.state(recs, h),
        }
      end
    end
  end
  return out
end

local function glob(pat)
  local lua = pat:gsub("[%^%$%(%)%%%.%[%]%+%-]", "%%%0"):gsub("%*", ".*"):gsub("%?", ".")
  return "^" .. lua .. "$"
end

-- The one agent WHO names: its short or full ID, its pane label, or its
-- title, where * and ? match as in a shell. Nil and why otherwise.
function M.find(list, who)
  local hits = {}
  local pat = who:find("[%*%?]") and glob(who)
  for _, a in ipairs(list) do
    local hit
    if pat then hit = a.title:match(pat)
    else hit = who == a.short or who == a.id or who == a.label or who == a.title end
    if hit then hits[#hits + 1] = a end
  end
  if #hits == 1 then return hits[1] end
  if #hits == 0 then return nil, "no agent matches " .. who .. " (seshi agents lists them)" end
  local names = {}
  for _, a in ipairs(hits) do names[#names + 1] = a.short .. " " .. a.title end
  return nil, who .. " matches more than one agent: " .. table.concat(names, "; ")
    .. ". Use its ID."
end

function M.by_id(list, id)
  for _, a in ipairs(list) do if a.id == id then return a end end
end

local function width(s) return #(s:gsub("[\128-\191]", "")) end
local function pad(s, n) return s .. string.rep(" ", math.max(0, n - width(s))) end

-- The table seshi agents prints; me marks the caller's own pane.
function M.format(list, me)
  if #list == 0 then return "no agents are running" end
  local rows = { { "ID", "HARNESS", "STATE", "TITLE", "SESSION" } }
  for _, a in ipairs(list) do
    rows[#rows + 1] = { a.short, a.harness.name, a.state, a.title,
      a.session_name .. (a.id == me and "  (you)" or "") }
  end
  local w = {}
  for _, r in ipairs(rows) do
    for i = 1, 4 do w[i] = math.max(w[i] or 0, width(r[i])) end
  end
  local lines = {}
  for _, r in ipairs(rows) do
    local cells = {}
    for i = 1, 4 do cells[i] = pad(r[i], w[i]) end
    cells[5] = r[5]
    lines[#lines + 1] = table.concat(cells, "  ")
  end
  return table.concat(lines, "\n")
end

return M
