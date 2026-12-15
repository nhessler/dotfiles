local scratch = require("scratch")
local fake = require("fake")
local T = {}

-- Session s1's window: pane a (in /p/app), focused unless said, and the
-- scratch float in state, if given.
local function world(state, focused)
  local f = fake.new()
  f.home = "s1"
  f.add_session("s1", "app")
  f.add_pane{ id = "a", session = "s1", cwd = "/p/app" }
  local floats = {}
  if state then
    floats[1] = { id = "L1", state = state, panes = { { id = "s", label = "scratch" } } }
  end
  f.add_window{ id = "w1", session = "s1", active = true, focused = focused or "a",
    panes = { { id = "a", rect = { 0, 0, 1, 1 } } }, floats = floats }
  return f
end

function T.toggle_makes_scratch_in_the_focused_panes_folder(t)
  local f = world()
  scratch.toggle(f, "s1", "a")
  local fl = f.ops_of("float")[1]
  t.eq(fl.label, "scratch")
  t.eq(fl.cwd, "/p/app")
  t.eq(fl.bounds[3], 0.8, "width")
end

function T.toggle_hides_scratch_when_it_has_focus(t)
  local f = world("normal", "s")
  scratch.toggle(f, "s1", "s")
  t.eq(f.ops[1].op, "set_float")
  t.eq(f.ops[1].state, "minimized")
end

function T.toggle_shows_scratch_otherwise(t)
  for _, state in ipairs{ "minimized", "normal" } do
    local f = world(state)
    scratch.toggle(f, "s1", "a")
    t.eq(f.ops[1].state, "normal", state)
    t.eq(f.ops[1].focus, true, state .. ": focused")
  end
end

function T.hide_unfocused_minimizes_scratch_that_lost_focus(t)
  local f = world("normal", "a")
  scratch.hide_unfocused(f, "s1", f.windows("s1").list[1])
  t.eq(#f.ops, 1, "ops")
  t.eq(f.ops[1].state, "minimized")
  for _, w in ipairs{ world("normal", "s"), world("minimized", "a") } do
    scratch.hide_unfocused(w, "s1", w.windows("s1").list[1])
    t.eq(#w.ops, 0, "left alone")
  end
end

return T
