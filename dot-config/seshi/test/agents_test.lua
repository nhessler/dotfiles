local agents = require("agents")
local fake = require("fake")
local T = {}

local function world()
  local f = fake.new()
  f.add_session("s1", "nhessler › dotfiles")
  f.add_session("s2", "electric-marsh")
  f.add_pane{ id = "block:aaaa-111111", session = "s1", app = "claude-code", state = "working", title = "dotfiles - CC [nh]" }
  f.add_pane{ id = "block:aaaa-222222", session = "s1", label = "web", app = "fish", state = "working" }
  f.add_pane{ id = "block:aaaa-333333", session = "s2", app = "claude-code", state = "idle", title = "dotfiles - CC [ll]" }
  f.add_pane{ id = "block:aaaa-444444", session = "s2" }
  f.me = "block:aaaa-111111"
  return f
end

function T.lists_agents_across_sessions(t)
  local list = agents.list(world())
  t.eq(#list, 2)
  t.eq(list[1].short, "111111")
  t.eq(list[2].session_name, "electric-marsh")
  t.eq(list[2].state, "idle")
end

function T.finds_by_id_label_and_title(t)
  local list = agents.list(world())
  t.eq(agents.find(list, "333333").short, "333333")
  t.eq(agents.find(list, "block:aaaa-333333").short, "333333")
  t.eq(agents.find(list, "dotfiles - CC [ll]").short, "333333")
  t.eq(agents.find(list, "*[ll]").short, "333333", "glob")
  t.eq(agents.find(list, "dotfiles*[nh]").short, "111111", "glob")
end

function T.find_refuses_none_or_many(t)
  local list = agents.list(world())
  local a, err = agents.find(list, "nobody")
  t.eq(a, nil)
  t.has(err, "no agent matches")
  a, err = agents.find(list, "dotfiles*")
  t.eq(a, nil)
  t.has(err, "more than one")
end

function T.format_marks_the_caller(t)
  local f = world()
  local out = agents.format(agents.list(f), f.me)
  t.has(out, "ID      HARNESS  STATE    TITLE")
  t.has(out, "111111  claude   working  dotfiles - CC [nh]  nhessler › dotfiles  (you)")
end

return T
