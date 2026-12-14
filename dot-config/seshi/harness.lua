-- What seshi knows about each agent harness (README rule 2): how to tell
-- it from its program status, how long it must rest before anything is
-- typed into it, and how to tell its input box is empty. Harnesses name and
-- draw themselves differently; add or correct an entry as each is tried.
local screen = require("screen")
local M = {}

local function claude_box(vt)
  local rows = screen.between_rules(vt)
  if not rows then return false, "its input box isn't on screen" end
  local text = table.concat(rows, "\n"):gsub("\194\160", " "):gsub("%s", "")
  if text == "" or text == "❯" then return true end
  return false, "its input box has a draft in it"
end

M.list = {
  -- Measured on Claude Code 2.1 in Rex 1.0.1: the box is the rows between
  -- the last two rules, its ❯ drawn gray. The empty-box rule is adapted
  -- from tuios's (MIT, github.com/Gaurav-Gosain/tuios, harness/manifests).
  { name = "claude", apps = { ["claude-code"] = true }, rest = 1, box = claude_box },
  -- Not tried in Rex yet: the app names are guesses, and there's no box
  -- rule, so they rest longer instead. tuios has measured Codex patterns
  -- to adapt once its screen has been looked at here.
  { name = "codex", apps = { codex = true }, rest = 3 },
  { name = "gemini", apps = { gemini = true, ["gemini-cli"] = true }, rest = 3 },
}

-- At rest: finished or idle. Never blocked (waiting on its person).
M.at_rest = { idle = true, done = true }

local function app(rec) return rec.effective_app or rec.app end

-- The harness a pane's status records belong to, or nil.
function M.find(records)
  for _, rec in ipairs(records or {}) do
    for _, h in ipairs(M.list) do
      if h.apps[app(rec) or ""] then return h end
    end
  end
end

-- Its state: idle, working, done, blocked or error (unknown counts as idle).
function M.state(records, h)
  for _, rec in ipairs(records or {}) do
    if h.apps[app(rec) or ""] then
      local s = rec.state
      if s == "working" or s == "done" or s == "blocked" or s == "error" then return s end
      return "idle"
    end
  end
  return "idle"
end

-- Whether its input box is empty: true, or false and why; nil when the
-- harness has no rule.
function M.box_empty(h, vt)
  if not h.box then return nil end
  return h.box(vt)
end

return M
