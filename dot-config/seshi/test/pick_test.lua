local pick = require("pick")
local fake = require("fake")
local T = {}

-- Three sessions. dotfiles and BuJo each have a window in layout's right
-- shape, its master (on the right) second in the tree; marsh has one pane.
local function world()
  local f = fake.new()
  f.add_session("s1", "dotfiles")
  f.add_session("s2", "BuJo")
  f.add_session("s3", "marsh")
  for _, p in ipairs{
    { id = "a-stack", session = "s1" }, { id = "a-master", session = "s1" },
    { id = "b-stack", session = "s2" }, { id = "b-master", session = "s2" },
    { id = "c-only", session = "s3" },
  } do f.add_pane(p) end
  local function shape(stack, master)
    return { { id = stack, rect = { 0, 0, 0.4, 1 } }, { id = master, rect = { 0.4, 0, 0.6, 1 } } }
  end
  f.add_window{ id = "w1", session = "s1", active = true, panes = shape("a-stack", "a-master") }
  f.add_window{ id = "w2", session = "s2", active = true, panes = shape("b-stack", "b-master") }
  f.add_window{ id = "w3", session = "s3", active = true, panes = { { id = "c-only", rect = { 0, 0, 1, 1 } } } }
  f.me = "a-stack"
  return f
end

local function last(list) return list[#list] end

function T.back_says_when_nothing_was_left_yet(t)
  local f = world()
  local code, why = pick.back(f, {})
  t.eq(code, 1)
  t.has(why, "no session to go back to")
  t.eq(#f.shown, 0)
end

function T.go_notes_the_leave_and_lands_on_the_master(t)
  local f = world()
  t.eq((pick.go(f, "BuJo", {})), 0)
  local v = pick.visits(f)[1]
  t.eq(v.session, "s1")
  t.eq(v.block, "a-stack", "the pane you were on")
  t.eq(last(f.focused).block, "b-master", "the master, not the first pane in the tree")
  t.eq(last(f.shown).session, "s2")
end

function T.back_returns_to_the_pane_you_left(t)
  local f = world()
  pick.go(f, "BuJo", {})
  f.me = "b-stack"
  t.eq((pick.back(f, {})), 0)
  t.eq(last(f.focused).session, "s1")
  t.eq(last(f.focused).block, "a-stack")
  t.eq(last(f.shown).session, "s1")
  t.eq(pick.visits(f)[1].session, "s2", "BuJo is now the one left last")
  t.eq(pick.visits(f)[2].session, "s1")
end

function T.back_skips_this_session_and_closed_ones(t)
  local f = world()
  f.fs.write("/state/seshi/visits", "s1\ta-master\t1\ngone\tx\t1\ns3\tc-only\t1\n")
  t.eq((pick.back(f, {})), 0)
  t.eq(last(f.shown).session, "s3")
end

function T.landing_uses_the_master_when_the_pane_left_is_gone(t)
  local f = world()
  f.fs.write("/state/seshi/visits", "s2\tb-closed\t1\n")
  t.eq(pick.landing(f, "s2"), "b-master")
end

function T.landing_in_a_one_pane_window_is_that_pane(t)
  t.eq(pick.landing(world(), "s3"), "c-only")
end

function T.go_by_id_works_and_to_here_does_nothing(t)
  local f = world()
  t.eq((pick.go(f, "s1", {})), 0)
  t.eq(#f.shown, 0)
  t.eq(#pick.visits(f), 0)
  t.eq((pick.go(f, "s3", {})), 0)
  t.eq(last(f.shown).session, "s3")
end

function T.go_to_an_unknown_session_fails(t)
  local f = world()
  local code, why = pick.go(f, "nope", {})
  t.eq(code, 1)
  t.has(why, "no session or pane nope")
  t.eq(#f.ops_of("create"), 0, "made nothing without a folder")
end

-- With a folder, a session that isn't there is made and shown, and the
-- session left is noted; one that is there is only shown.
function T.go_with_a_folder_makes_a_missing_session(t)
  local f = world()
  t.eq((pick.go(f, "nhessler › seshi", { dir = "/p/seshi" })), 0)
  local made = f.ops_of("create")
  t.eq(#made, 1)
  t.eq(made[1].name, "nhessler › seshi")
  t.eq(made[1].dir, "/p/seshi")
  t.eq(last(f.shown).session, made[1].id)
  t.eq(last(f.focused).block, made[1].id .. "-shell", "lands on its shell")
  t.eq(pick.visits(f)[1].session, "s1", "noted the leave")
  t.eq((pick.go(f, "BuJo", { dir = "/p/bujo" })), 0)
  t.eq(#f.ops_of("create"), 1, "BuJo was there")
  t.eq(last(f.shown).session, "s2")
end

function T.go_says_why_a_session_couldnt_be_made(t)
  local f = world()
  f.create_err = "label taken"
  local code, why = pick.go(f, "x", { dir = "/p/x" })
  t.eq(code, 1)
  t.has(why, "couldn't make session x: label taken")
  t.eq(#f.shown, 0)
end

-- The multiplexer is told the session being left, so it can switch the
-- app that shows it.
function T.show_is_told_the_session_left(t)
  local f = world()
  pick.go(f, "BuJo", {})
  t.eq(last(f.shown).near, "s1")
end

function T.here_names_the_session_you_are_in(t)
  local f = world()
  t.eq(pick.here(f), "dotfiles")
  t.eq(pick.here(f, "c-only"), "marsh")
  t.eq(pick.here(f, "gone"), nil)
end

function T.cli_pick_here_and_go_with_a_folder(t)
  local cli = require("cli")
  local f = world()
  cli.run(f, { "pick", "here" })
  t.eq(f.stopped, 0)
  t.eq(f.out[1], "dotfiles")
  local g = world()
  cli.run(g, { "pick", "go", "new one", "--dir", "/p/n", "--from", "b-stack" })
  t.eq(g.stopped, 0)
  t.eq(g.ops_of("create")[1].dir, "/p/n")
  t.eq(last(g.shown).near, "s2", "left BuJo")
  local h = world()
  cli.run(h, { "pick", "back", "--dir", "/p/n" })
  t.eq(h.stopped, 1, "--dir is go's alone")
  local k = world()
  k.me = "gone"
  cli.run(k, { "pick", "here" })
  t.eq(k.stopped, 1)
  t.has(k.errs[1], "can't tell which session")
end

function T.go_to_a_pane_lands_on_it(t)
  local f = world()
  t.eq((pick.go(f, "b-stack", {})), 0)
  t.eq(last(f.focused).block, "b-stack", "that pane, not the master")
  t.eq(last(f.shown).session, "s2")
  t.eq(pick.visits(f)[1].block, "a-stack", "the leave is noted as for a session")
end

function T.go_to_a_pane_here_focuses_it(t)
  local f = world()
  t.eq((pick.go(f, "a-master", {})), 0)
  t.eq(last(f.focused).block, "a-master")
  t.eq(#f.shown, 0, "no switch")
  t.eq(#pick.visits(f), 0, "and nothing noted")
end

function T.step_wraps_around(t)
  local f = world()
  f.me = "c-only"
  pick.step(f, 1, {})
  t.eq(last(f.shown).session, "s1", "next after the last is the first")
  f.me = "a-master"
  pick.step(f, -1, {})
  t.eq(last(f.shown).session, "s3", "previous before the first is the last")
end

function T.from_names_the_pane_and_client_the_app(t)
  local f = world()
  f.me = nil
  t.eq((pick.go(f, "BuJo", { from = "a-master", client = "app-1" })), 0)
  t.eq(pick.visits(f)[1].block, "a-master")
  t.eq(last(f.shown).client, "app-1")
end

function T.a_missing_app_is_reported(t)
  local f = world()
  f.no_app = true
  local code, why = pick.go(f, "BuJo", {})
  t.eq(code, 1)
  t.has(why, "no Rex app")
end

function T.the_record_keeps_only_so_many(t)
  local f = world()
  local keep = pick.defaults.keep
  pick.defaults.keep = 2
  pick.leave(f, "s1", "a"); pick.leave(f, "s2", "b"); pick.leave(f, "s3", "c")
  pick.defaults.keep = keep
  local v = pick.visits(f)
  t.eq(#v, 2)
  t.eq(v[1].session, "s3")
  t.eq(v[2].session, "s2")
end

function T.list_is_most_recent_first_with_agent_states(t)
  local f = world()
  f.add_session("s4", "quiet")
  f.pane("a-master").app, f.pane("a-master").state = "claude-code", "working"
  f.pane("b-master").app, f.pane("b-master").state = "claude-code", "idle"
  f.pane("c-only").app, f.pane("c-only").state = "claude-code", "blocked"
  pick.leave(f, "s3", "c-only")
  pick.leave(f, "s1", "a-stack")
  local got = {}
  for _, s in ipairs(pick.list(f)) do got[#got + 1] = s.name .. "=" .. s.status end
  t.eq(table.concat(got, " "), "dotfiles=work marsh=need BuJo=wait quiet=none")
end

return T
