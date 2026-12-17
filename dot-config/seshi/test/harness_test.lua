-- claude-empty.vt and claude-draft.vt are the bottoms of real Claude Code
-- panes in Rex. With a draft, Claude draws its ❯ in the default color, not
-- gray, and the spaces between words as cursor moves (CSI 1 C). The
-- suggestion fixtures are the empty capture with text added to the box:
-- how a suggestion would be drawn, not captures of one.
local harness = require("harness")
local T = {}

local function claude() return harness.find({ { app = "claude-code", state = "idle" } }) end

function T.finds_claude_by_its_app(t)
  t.eq(claude().name, "claude")
  t.eq(harness.find({ { app = "fish", state = "working" } }), nil, "a shell isn't an agent")
  t.eq(harness.find({ { app = "cargo", state = "working" } }), nil, "nor is any other program")
end

function T.finds_it_by_effective_app(t)
  local h = harness.find({ { effective_app = "claude-code", state = "working" } })
  t.eq(h and h.name, "claude")
end

function T.state_reads_the_harness_record(t)
  local h = claude()
  local recs = { { app = "fish", state = "working" }, { app = "claude-code", state = "blocked" } }
  t.eq(harness.state(recs, h), "blocked")
  t.eq(harness.state({ { app = "claude-code", state = "napping" } }, h), "idle", "unknown is idle")
end

function T.at_rest_never_includes_blocked(t)
  t.ok(harness.at_rest.idle and harness.at_rest.done)
  t.ok(not harness.at_rest.blocked and not harness.at_rest.working)
end

function T.claude_box_empty(t)
  t.eq(harness.box_empty(claude(), t.fixture("claude-empty.vt")), true)
end

function T.claude_box_with_a_draft(t)
  local empty, why = harness.box_empty(claude(), t.fixture("claude-draft.vt"))
  t.eq(empty, false)
  t.has(why, "draft")
end

function T.claude_box_suggestions_count_as_empty(t)
  t.eq(harness.box_empty(claude(), t.fixture("claude-suggest-gray.vt")), true, "gray")
  t.eq(harness.box_empty(claude(), t.fixture("claude-suggest-faint.vt")), true, "faint")
end

function T.claude_box_missing_holds(t)
  local empty, why = harness.box_empty(claude(), "no box here")
  t.eq(empty, false)
  t.has(why, "isn't on screen")
end

function T.no_box_rule_means_nil(t)
  local codex = harness.find({ { app = "codex", state = "idle" } })
  t.eq(harness.box_empty(codex, "anything"), nil)
  t.ok(codex.rest > claude().rest, "rests longer instead")
end

return T
