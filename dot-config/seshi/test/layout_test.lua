local layout = require("layout")
local fake = require("fake")
local T = {}

-- A session s1 with one active window w1, cols columns wide, holding the
-- panes in spec: { id, x, y, w, h } each, in tree order. A pane's columns
-- are its share of the window's. o: focused, zoomed, floats, and per pane
-- (by ID) app and label.
local function world(cols, spec, o)
  o = o or {}
  layout.forget()
  local f = fake.new()
  f.home = "s1"
  f.add_session("s1", "app")
  local tiled = {}
  for _, s in ipairs(spec) do
    local id = s[1]
    local extra = (o.panes or {})[id] or {}
    f.add_pane{ id = id, session = "s1", columns = cols and math.floor(cols * s[4] + 0.5),
      app = extra.app, label = extra.label, cwd = extra.cwd }
    tiled[#tiled + 1] = { id = id, rect = { s[2], s[3], s[4], s[5] } }
  end
  f.add_window{ id = "w1", session = "s1", active = true, panes = tiled,
    focused = o.focused, zoomed = o.zoomed, floats = o.floats }
  return f
end

local function window(f) return f.windows("s1").list[1] end
local function tend(f) layout.tend(f, "s1", window(f), "w1") end
-- The window w1 after a change, as the multiplexer would list it: the
-- panes in spec, any new ones added to the fake.
local function reshape(f, spec, focused)
  local tiled = {}
  for _, s in ipairs(spec) do
    if not f.pane(s[1]) then f.add_pane{ id = s[1], session = "s1" } end
    tiled[#tiled + 1] = { id = s[1], rect = { s[2], s[3], s[4], s[5] } }
  end
  return { id = "w1", tiled = tiled, focused = focused, floats = {} }
end

local function near(t, got, want, what) t.ok(math.abs(got - want) < 1e-6, (what or "ratio") .. " " .. got .. " ~ " .. want) end
local function move_is(t, m, id, anchor, direction, side, ratio)
  t.eq(m.id, id, "moved")
  t.eq(m.anchor, anchor, "beside")
  t.eq(m.direction, direction, "direction")
  t.eq(m.side, side, "side")
  near(t, m.ratio, ratio)
end

-- a is the master on the right at 60%, b and c the stack on the left.
local RIGHT3 = { { "a", 0.4, 0, 0.6, 1 }, { "b", 0, 0, 0.4, 0.5 }, { "c", 0, 0.5, 0.4, 0.5 } }

function T.order_reads_a_right_shape(t)
  local f = world(200, RIGHT3)
  local order = layout.order(window(f).tiled)
  t.eq(table.concat(order, ","), "a,b,c")
end

function T.order_reads_a_center_shape(t)
  local f = world(300, { { "l", 0, 0, 0.3, 1 }, { "m", 0.3, 0, 0.4, 1 }, { "r", 0.7, 0, 0.3, 1 } })
  t.eq(table.concat(layout.order(window(f).tiled), ","), "m,l,r")
end

function T.order_is_nil_out_of_shape(t)
  local f = world(200, { { "a", 0, 0, 1, 0.5 }, { "b", 0, 0.5, 1, 0.5 } })
  t.eq(layout.order(window(f).tiled), nil)
end

function T.tend_puts_the_master_right_for_two_panes(t)
  local f = world(200, { { "a", 0, 0, 0.5, 1 }, { "b", 0.5, 0, 0.5, 1 } }, { focused = "b" })
  tend(f)
  local moves = f.ops_of("move")
  t.eq(#moves, 1, "moves")
  move_is(t, moves[1], "b", "a", "horizontal", "before", 0.4)
  t.eq(f.focused[1].block, "b", "focus kept on the new pane")
end

function T.tend_centers_three_panes_in_a_wide_window(t)
  local f = world(300, { { "a", 0, 0, 0.5, 1 }, { "b", 0.5, 0, 0.5, 0.5 }, { "c", 0.5, 0.5, 0.5, 0.5 } })
  tend(f)
  local moves = f.ops_of("move")
  t.eq(#moves, 2, "moves")
  move_is(t, moves[1], "b", "a", "horizontal", "before", 0.3)
  move_is(t, moves[2], "c", "a", "horizontal", "after", 0.4 / 0.7)
end

function T.tend_keeps_three_panes_right_in_a_narrow_window(t)
  local f = world(200, { { "a", 0, 0, 0.5, 1 }, { "b", 0.5, 0, 0.5, 0.5 }, { "c", 0.5, 0.5, 0.5, 0.5 } })
  tend(f)
  local moves = f.ops_of("move")
  t.eq(#moves, 2, "moves")
  move_is(t, moves[1], "b", "a", "horizontal", "before", 0.4)
  move_is(t, moves[2], "c", "b", "vertical", "after", 0.5)
end

function T.tend_leaves_a_window_in_shape_alone(t)
  local f = world(200, RIGHT3)
  tend(f)
  t.eq(#f.ops, 0, "ops")
end

function T.tend_waits_while_a_pane_is_zoomed(t)
  local f = world(200, { { "a", 0, 0, 0.5, 1 }, { "b", 0.5, 0, 0.5, 1 } }, { zoomed = "a" })
  tend(f)
  t.eq(#f.ops, 0, "ops")
end

function T.tend_puts_a_new_pane_at_the_end_of_the_stack(t)
  local f = world(200, RIGHT3)
  tend(f)
  -- d splits b: the stack column now reads b, d, c.
  local w = reshape(f, { { "a", 0.4, 0, 0.6, 1 }, { "b", 0, 0, 0.4, 0.25 }, { "d", 0, 0.25, 0.4, 0.25 },
    { "c", 0, 0.5, 0.4, 0.5 } }, "d")
  for _, id in ipairs{ "a", "b", "c", "d" } do f.pane(id).columns = id == "a" and 120 or 80 end
  layout.tend(f, "s1", w, "w1")
  local moves = f.ops_of("move")
  t.eq(#moves, 3, "moves")
  move_is(t, moves[1], "b", "a", "horizontal", "before", 0.4)
  move_is(t, moves[2], "c", "b", "vertical", "after", 1 / 3)
  move_is(t, moves[3], "d", "c", "vertical", "after", 0.5)
end

function T.tend_hands_the_master_to_the_pane_focused_last_when_it_closes(t)
  local f = world(200, RIGHT3, { focused = "a" })
  tend(f)
  layout.tend(f, "s1", reshape(f, RIGHT3, "b"), "w1")
  layout.tend(f, "s1", reshape(f, RIGHT3, "c"), "w1")
  -- a closes; b and c share the window, one above the other. c was focused
  -- last, so it takes over, though b is older.
  local w = reshape(f, { { "b", 0, 0, 1, 0.5 }, { "c", 0, 0.5, 1, 0.5 } }, "c")
  f.pane("b").columns, f.pane("c").columns = 200, 200
  layout.tend(f, "s1", w, "w1")
  local moves = f.ops_of("move")
  t.eq(#moves, 1, "moves")
  move_is(t, moves[1], "b", "c", "horizontal", "before", 0.4)
end

function T.focus_master_focuses_the_master(t)
  local f = world(200, RIGHT3, { focused = "c" })
  layout.focus_master(f, "s1")
  t.eq(f.focused[1].block, "a")
end

function T.focus_step_walks_the_order_and_wraps(t)
  local f = world(200, RIGHT3, { focused = "c" })
  t.eq(layout.focus_step(f, "s1", 1), true)
  t.eq(f.focused[1].block, "a", "after c, wrapping")
  t.eq(layout.focus_step(f, "s1", -1), true)
  t.eq(f.focused[2].block, "b", "before c")
end

function T.focus_step_is_false_outside_the_layout(t)
  local f = world(200, RIGHT3, { focused = "float-pane" })
  t.eq(layout.focus_step(f, "s1", 1), false)
  t.eq(#f.focused, 0, "focused")
end

function T.reorder_swaps_with_the_master_or_a_neighbour(t)
  local f = world(200, RIGHT3)
  layout.reorder(f, "s1", "c", "promote")
  layout.reorder(f, "s1", "b", 1)
  layout.reorder(f, "s1", "a", -1)
  local swaps = f.ops_of("swap")
  t.eq(#swaps, 2, "swaps (the master has nothing before it)")
  t.eq(swaps[1].a .. ">" .. swaps[1].b, "c>a")
  t.eq(swaps[2].a .. ">" .. swaps[2].b, "b>c")
  t.eq(f.focused[1].block, "c", "the promoted pane is focused")
end

function T.promote_agent_takes_the_first_agent_then_the_next(t)
  local agents = { panes = { b = { app = "claude" }, c = { app = "codex" } } }
  local f = world(200, RIGHT3, agents)
  layout.promote_agent(f, "s1")
  t.eq(f.ops_of("swap")[1].a .. ">" .. f.ops_of("swap")[1].b, "b>a")
  t.eq(f.focused[1].block, "b")
  -- With b the master, the next agent takes over.
  local g = world(200, { { "b", 0.4, 0, 0.6, 1 }, { "a", 0, 0, 0.4, 0.5 }, { "c", 0, 0.5, 0.4, 0.5 } }, agents)
  layout.promote_agent(g, "s1")
  t.eq(g.ops_of("swap")[1].a .. ">" .. g.ops_of("swap")[1].b, "c>b")
end

function T.promote_agent_does_nothing_without_agents(t)
  local f = world(200, RIGHT3)
  layout.promote_agent(f, "s1")
  t.eq(#f.ops, 0, "ops")
  t.eq(#f.focused, 0, "focused")
end

function T.entries_come_from_the_nearest_layout_file(t)
  local f = fake.new()
  f.files["/p/app/.seshi/layout"] = "web\n- # an unnamed pane\n\n# a comment\n  test  \n"
  local entries, root = layout.entries(f, "/p/app/lib/deep")
  t.eq(root, "/p/app")
  t.eq(#entries, 3, "entries")
  t.eq(entries[1], "web")
  t.eq(entries[2], false, "- is an unnamed pane")
  t.eq(entries[3], "test")
  t.eq(layout.entries(f, "/elsewhere"), nil, "none")
end

function T.arrange_opens_the_panes_a_layout_lists(t)
  local f = world(200, { { "a", 0, 0, 1, 1 } }, { focused = "a", panes = { a = { app = "claude" } } })
  t.eq(layout.arrange(f, "s1", { "web", false }, "/p/app"), true)
  local splits = f.ops_of("split")
  t.eq(#splits, 2, "splits")
  t.eq(splits[1].label, "web")
  t.eq(splits[1].cwd, "/p/app")
  t.eq(splits[1].focus, false, "focus")
  t.eq(splits[2].label, nil, "an unnamed pane")
  local moves = f.ops_of("move")
  move_is(t, moves[1], "new1", "a", "horizontal", "before", 0.4)
  move_is(t, moves[2], "new2", "new1", "vertical", "after", 0.5)
  t.eq(f.focused[#f.focused].block, "a", "focus put back")
end

function T.arrange_hands_a_listed_master_to_an_agent(t)
  local f = world(200, { { "a", 0.4, 0, 0.6, 1 }, { "b", 0, 0, 0.4, 1 } },
    { panes = { a = { label = "web" }, b = { app = "claude" } } })
  layout.arrange(f, "s1", { "web" }, "/p/app")
  t.eq(#f.ops_of("split"), 0, "splits")
  move_is(t, f.ops_of("move")[1], "a", "b", "horizontal", "before", 0.4)
end

function T.arrange_says_why_a_pane_could_not_open(t)
  local f = world(200, { { "a", 0, 0, 1, 1 } })
  f.split_err = "no room"
  local ok, err = layout.arrange(f, "s1", { "web" }, "/p/app")
  t.eq(ok, nil)
  t.eq(err, "no room")
end

function T.new_pane_opens_in_the_focused_panes_folder(t)
  local f = world(200, { { "a", 0, 0, 1, 1 } }, { panes = { a = { cwd = "/p/app" } } })
  layout.new_pane(f, "s1", "a")
  local s = f.ops_of("split")[1]
  t.eq(s.anchor, "a")
  t.eq(s.cwd, "/p/app")
  t.eq(s.focus, true, "focus")
end

function T.float_centers_a_picker_as_wide_as_it_asks(t)
  local f = world(200, { { "a", 0, 0, 1, 1 } })
  layout.float(f, "s1", "sessions", { command = { "pick" }, env = { X = "1" } })
  local fl = f.ops_of("float")[1]
  t.eq(fl.label, "sessions")
  t.eq(fl.command[1], "pick")
  t.eq(fl.env.X, "1")
  near(t, fl.bounds[1], 0.34, "x")
  near(t, fl.bounds[2], 0.1, "y")
  near(t, fl.bounds[3], 0.32, "width")
  near(t, fl.bounds[4], 0.8, "height")
end

function T.float_takes_a_share_when_the_width_is_unknown(t)
  local f = world(nil, { { "a", 0, 0, 1, 1 } })
  layout.float(f, "s1", "jobs", { cwd = "/p/app" })
  local fl = f.ops_of("float")[1]
  near(t, fl.bounds[3], 0.4, "width")
  t.eq(fl.cwd, "/p/app")
end

function T.float_toggle_closes_an_open_one(t)
  local floats = { { id = "L1", state = "normal", panes = { { id = "m", label = "mail" } } } }
  local f = world(200, { { "a", 0, 0, 1, 1 } }, { floats = floats })
  layout.float(f, "s1", "mail", { toggle = true, from = "m" })
  t.eq(f.ops[1].op, "write", "from inside")
  t.eq(f.ops[1].data, "\27", "an Esc")
  layout.float(f, "s1", "mail", { toggle = true, from = "a" })
  t.eq(f.ops[2].op, "close_float", "from another pane")
  t.eq(f.ops[2].layer, "L1")
  t.eq(#f.ops_of("float"), 0, "opened none")
end

return T
