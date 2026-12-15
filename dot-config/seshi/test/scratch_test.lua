local scratch = require("scratch")
local fake = require("fake")
local T = {}

-- Session s1's window: pane a (in /p/app), focused unless said, and the
-- scratch float in state, if given.
local function world(state, focused)
  scratch.forget()
  scratch.forget_seen()
  local f = fake.new()
  f.home = "s1"
  f.add_session("s1", "app")
  f.add_pane{ id = "a", session = "s1", cwd = "/p/app" }
  f.add_pane{ id = "b", session = "s1" }
  f.add_pane{ id = "s", session = "s1", label = "scratch" }
  local floats = {}
  if state then
    floats[1] = { id = "L1", state = state, panes = { { id = "s", label = "scratch" } } }
  end
  f.add_window{ id = "w1", session = "s1", active = true, focused = focused or "a",
    panes = { { id = "a", rect = { 0.4, 0, 0.6, 1 } }, { id = "b", rect = { 0, 0, 0.4, 1 } } },
    floats = floats }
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

-- Shown from b, hidden from scratch: focus goes back to b before it hides,
-- not to whichever pane the multiplexer would pick.
function T.toggle_puts_focus_back_where_scratch_was_shown_from(t)
  local f = world("minimized", "b")
  scratch.toggle(f, "s1", "b")
  scratch.toggle(f, "s1", "s")
  t.eq(#f.focused, 1, "focused")
  t.eq(f.focused[1].block, "b")
  t.eq(f.ops[#f.ops].state, "minimized", "then hidden")
end

-- With that pane gone, or nothing remembered (the config reloaded), the
-- layout's master gets focus.
function T.toggle_falls_back_to_the_master(t)
  local f = world("minimized", "b")
  scratch.toggle(f, "s1", "b")
  f.remove_pane("b")
  scratch.toggle(f, "s1", "s")
  t.eq(f.focused[1].block, "a", "the master")
  local g = world("normal", "s")
  scratch.toggle(g, "s1", "s")
  t.eq(g.focused[1].block, "a", "nothing remembered")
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

-- The watcher's view of window w1: focused, and the scratch float in
-- state, if given.
local TILED = { { id = "a", rect = { 0.4, 0, 0.6, 1 } }, { id = "b", rect = { 0, 0, 0.4, 1 } } }
local function seen(focused, state)
  local floats = {}
  if state then floats[1] = { id = "L1", state = state, panes = { { id = "s", label = "scratch" } } } end
  return { id = "w1", focused = focused, tiled = TILED, floats = floats }
end

-- Typing exit in scratch closes its float with focus in it, and the
-- multiplexer focuses a pane of its choosing (a): back to b.
function T.follow_puts_focus_back_when_scratchs_shell_exits(t)
  local f = world()
  scratch.follow(f, "s1", seen("b"))
  scratch.follow(f, "s1", seen("s", "normal"))
  scratch.follow(f, "s1", seen("a"))
  t.eq(#f.focused, 1, "focused")
  t.eq(f.focused[1].block, "b")
end

-- Scratch hidden, or closed without focus: focus is left where it is,
-- even when it moves in the same change that closes scratch.
function T.follow_leaves_focus_alone_otherwise(t)
  local f = world()
  scratch.follow(f, "s1", seen("b"))
  scratch.follow(f, "s1", seen("s", "normal"))
  scratch.follow(f, "s1", seen("a", "minimized"))
  scratch.follow(f, "s1", seen("b"))
  t.eq(#f.focused, 0, "focused")
  t.eq(#f.ops, 0, "and nothing else: hiding is hide_unfocused's")
end

return T
