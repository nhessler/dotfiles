-- tsesh's session_status for Rex, run with `rex do`: every session in
-- sidebar order as label<TAB>status, where status is the most urgent state
-- its programs report over OSC 7501 -- need (blocked or error), wait (idle or
-- done), work (working), or none. One script, so the picker makes one call
-- instead of one per session and block.

-- A script's connection can only call into sessions it's attached to (Rex
-- 1.0); this attaches it to all of them without joining any.
rex.call("session.attach_all", { event_scope = "session" })

local term = "com.superlogical.terminal"
local rank = { blocked = 3, error = 3, working = 1, idle = 2, done = 2 }
-- A shell's records (rex/run.lua's, reported by fish) aren't an agent's.
local shells = { fish = true, bash = true, zsh = true, sh = true }
local names = { [3] = "need", [2] = "wait", [1] = "work", [0] = "none" }

for _, s in ipairs(rex.call("session.list", {}).sessions or {}) do
  local worst = 0
  for _, b in ipairs(rex.call("session.list_blocks", { session_id = s.session_id }).blocks or {}) do
    if b.flavor and b.flavor:find(term, 1, true) == 1 then
      -- A block call goes to the caller's own session unless it names one.
      local ok, ps = pcall(rex.block.call, term, "program_status",
        { session_id = s.session_id, block_id = b.block_id })
      for _, r in ipairs(ok and ps and ps.records or {}) do
        local n = shells[r.effective_app or r.app] and 0 or (rank[r.state] or 0)
        if n > worst then worst = n end
      end
    end
  end
  print(s.label .. "\t" .. names[worst])
end
