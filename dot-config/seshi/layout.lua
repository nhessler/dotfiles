-- seshi layout: the master-stack layout for Rex windows, as tuios's: one
-- master pane and a stack of the rest. watch.lua keeps every window in
-- shape (tend); Rex's init.lua binds leader m to focus the master
-- (focus_master), f and b to walk the order (focus_step), M, F and B to
-- reorder it (reorder), A to promote agents (promote_agent), and = to
-- arrange the window as the project's .seshi/layout lists (arrange).
--
--   1 pane                       left alone
--   2 panes                      master right at 60%
--   3+, side columns >= 80 cols  master center at 40%, the stack either side
--   3+, too narrow for that      master right at 60%, the stack on the left
--
-- The order is the master, then the stack, which reads like text: down the
-- left column, then down the right (the left taking the odd one out). So
-- with 5 panes the left holds stack panes 1 and 2 and the right 3 and 4;
-- a sixth moves 3 to the bottom of the left. With the stack in one column
-- on the left, it's the same order top to bottom, so nothing jumps around
-- between the shapes. Rex has no layouts, so the order is read back from
-- where the panes sit, and a shape is built by moving every stack pane
-- beside the master.

local M = {}

local RIGHT_MASTER  = 0.6  -- the master's share of the width, stack on the left
local CENTER_MASTER = 0.4  -- the master's share in the center
local MIN_SIDE      = 80   -- the narrowest side column (in columns) for center
local EPS           = 0.01

local term = "com.superlogical.terminal"

local function near(a, b) return math.abs(a - b) < EPS end

-- A layout tree's panes, as { id, rect } with rect = { x, y, w, h } in
-- fractions of the window.
local function leaves(node, out)
  out = out or {}
  if node and node.block_id then
    out[#out + 1] = { id = node.block_id, rect = node.rect }
  elseif node and node.split then
    leaves(node.split.before, out)
    leaves(node.split.after, out)
  end
  return out
end

local function tiled_panes(window)
  for _, layer in ipairs(window.layers or {}) do
    if layer.kind == "tiled" then return leaves(layer.layout) end
  end
  return {}
end

-- The window's width in columns: each terminal's columns over its share of
-- the width. Right after panes move, Rex has new shares but old sizes, and
-- the panes disagree; that's nil (unknown) until the sizes catch up, or
-- with loose, the narrowest guess.
local function window_columns(sid, panes, loose)
  local lo, hi
  for _, p in ipairs(panes) do
    local ok, size = pcall(rex.block.call, term, "size", { session_id = sid, block_id = p.id })
    if ok and size and size.columns and p.rect[3] > 0 then
      local c = size.columns / p.rect[3]
      lo, hi = math.min(lo or c, c), math.max(hi or c, c)
    end
  end
  if lo and (loose or hi / lo < 1.05) then return lo end
end

-- The shape n panes take in a window cols wide.
local function want_shape(n, cols)
  if n >= 3 and cols and cols * (1 - CENTER_MASTER) / 2 >= MIN_SIDE then return "center" end
  return "right"
end

-- The order of panes that are in a shape, read from where they sit, with
-- the shape and whether its sizes are right. Nil when they're in neither.
local function read_shape(panes)
  if #panes < 2 then return nil end
  local cols, byx = {}, {}
  for _, p in ipairs(panes) do
    local x = math.floor(p.rect[1] * 1000 + 0.5)
    if not byx[x] then
      byx[x] = { x = p.rect[1], w = p.rect[3], panes = {} }
      cols[#cols + 1] = byx[x]
    end
    table.insert(byx[x].panes, p)
  end
  table.sort(cols, function(a, b) return a.x < b.x end)
  -- Each column must be one stack of panes, as wide as it, top to bottom.
  local sized = true
  for _, c in ipairs(cols) do
    table.sort(c.panes, function(a, b) return a.rect[2] < b.rect[2] end)
    local h = 0
    for _, p in ipairs(c.panes) do
      if not near(p.rect[3], c.w) then return nil end
      if not near(p.rect[4], 1 / #c.panes) then sized = false end
      h = h + p.rect[4]
    end
    if not near(h, 1) then return nil end
  end

  local order
  if #cols == 2 and #cols[2].panes == 1 then
    order = { cols[2].panes[1].id }
    for _, p in ipairs(cols[1].panes) do order[#order + 1] = p.id end
    return order, "right", sized and near(cols[2].w, RIGHT_MASTER)
  elseif #cols == 3 and #cols[2].panes == 1 then
    local l, r = cols[1].panes, cols[3].panes
    if #l ~= #r and #l ~= #r + 1 then return nil end
    order = { cols[2].panes[1].id }
    for _, list in ipairs{ l, r } do
      for _, p in ipairs(list) do order[#order + 1] = p.id end
    end
    return order, "center", sized and near(cols[2].w, CENTER_MASTER) and near(cols[1].w, cols[3].w)
  end
end

-- A window's tiled panes ({ id, rect }) in layout order, master first, or
-- nil when they aren't in one of its shapes. It touches no multiplexer, so
-- seshi's pick uses it to find a session's master.
function M.order(panes) return (read_shape(panes)) end

-- Arrange panes in order, as shape: every stack pane is moved beside the
-- master or the pane above it, which leaves nothing of the old tree.
local function build(sid, order, shape)
  local function move(id, anchor, direction, side, ratio)
    rex.session.move_block{ session_id = sid, block_id = id, anchor_block_id = anchor,
      direction = direction, side = side, ratio = ratio }
  end
  -- ids[1] is in place; stack the rest below it, in equal heights.
  local function column(ids)
    for i = 2, #ids do move(ids[i], ids[i - 1], "vertical", "after", 1 / (#ids - i + 2)) end
  end

  local master = order[1]
  if shape == "center" then
    -- The stack reads down the left column, then down the right, the left
    -- taking the odd one out.
    local left, right = {}, {}
    local split = 1 + math.ceil((#order - 1) / 2)
    for i = 2, #order do
      local side = (i <= split) and left or right
      side[#side + 1] = order[i]
    end
    local side = (1 - CENTER_MASTER) / 2
    move(left[1], master, "horizontal", "before", side)
    move(right[1], master, "horizontal", "after", CENTER_MASTER / (1 - side))
    column(left)
    column(right)
  else
    local stack = {}
    for i = 2, #order do stack[#stack + 1] = order[i] end
    move(stack[1], master, "horizontal", "before", 1 - RIGHT_MASTER)
    column(stack)
  end
end

local function same(a, b)
  if #a ~= #b then return false end
  for i = 1, #a do if a[i] ~= b[i] then return false end end
  return true
end

-- What watch.lua remembers per window: the order, the set of panes and the
-- width it last shaped for, and the panes most recently focused.
local memory = {}

-- The order after panes opened or closed: the master stays (or, if it
-- closed, the pane focused most recently takes its place), the stack keeps
-- its order, and new panes join the end of it, oldest first (Rex's block
-- IDs sort by creation time). With nothing remembered, the oldest pane is
-- the master: the one that was split.
local function merge(mem, panes)
  local here, ids = {}, {}
  for _, p in ipairs(panes) do here[p.id] = true; ids[#ids + 1] = p.id end
  table.sort(ids)
  local prev = mem.order or {}
  local master = prev[1]
  if not here[master] then
    master = nil
    if #prev > 0 then
      for _, id in ipairs(mem.focus) do
        if here[id] then master = id; break end
      end
    end
    master = master or ids[1]
  end
  local order, placed = { master }, { [master] = true }
  for _, id in ipairs(prev) do
    if here[id] and not placed[id] then order[#order + 1] = id; placed[id] = true end
  end
  for _, id in ipairs(ids) do
    if not placed[id] then order[#order + 1] = id end
  end
  return order
end

-- Keep one window in shape: called by watch.lua whenever the session's view
-- or a terminal's size changes. It shapes the window when panes opened or
-- closed, or its width changed, and only if it's out of shape -- so its own
-- moves don't set it off again, and a border you drag stays put until the
-- next change. A window with a zoomed pane waits until the zoom is undone.
function M.tend(sid, window, active)
  local panes = tiled_panes(window)
  local mem = memory[window.window_id] or { focus = {} }
  memory[window.window_id] = mem
  local ids = {}
  for _, p in ipairs(panes) do ids[#ids + 1] = p.id end
  table.sort(ids)
  local set = table.concat(ids, ",")

  -- Panes moved but none came or went (leader m, F, B): read the new order.
  -- When panes did come or go, trust what's read only if its sizes are
  -- right too, as after leader = (arrange), which opens panes and shapes
  -- the window in one go. A pane split in two reads as a shape as well,
  -- with the new half as master, but at the wrong widths.
  local current, shape, sized = read_shape(panes)
  local trust = mem.set == set or sized
  local order = (current and trust) and current or merge(mem, panes)
  mem.order = order

  local cols = window_columns(sid, panes)
  local resized = cols and mem.cols and math.abs(cols - mem.cols) > 2
  if (mem.set ~= set or resized or not mem.cols) and not window.tiled_zoomed_block_id then
    cols = cols or mem.cols
    if #panes >= 2 and cols then
      local want = want_shape(#panes, cols)
      if not (current and same(current, order) and shape == want and sized) then
        build(sid, order, want)
        if window.focused_block_id and window.window_id == active then
          rex.session.focus_block{ session_id = sid, block_id = window.focused_block_id }
        end
      end
    end
    if cols or #panes < 2 then mem.set, mem.cols = set, cols end
  end

  -- Recently focused panes, newest first, for when the master closes.
  local f = window.focused_block_id
  if f and mem.focus[1] ~= f then
    for i = #mem.focus, 1, -1 do if mem.focus[i] == f then table.remove(mem.focus, i) end end
    table.insert(mem.focus, 1, f)
    mem.focus[21] = nil
  end
end

-- Leader m: focus the master of the active window (from a floating pane too).
function M.focus_master()
  local view = rex.session.view{}
  for _, w in ipairs(view and view.windows or {}) do
    if w.window_id == view.active_window_id then
      local order = read_shape(tiled_panes(w))
      if order then rex.session.focus_block{ block_id = order[1] } end
      return
    end
  end
end

-- Leader f (1) and b (-1): focus the next or previous pane in the order,
-- wrapping around. False when the active window isn't in a shape or focus
-- is outside it (a floating pane), so the caller can use Rex's own.
function M.focus_step(step)
  local view = rex.session.view{}
  for _, w in ipairs(view and view.windows or {}) do
    if w.window_id == view.active_window_id then
      local order = read_shape(tiled_panes(w)) or {}
      for i, id in ipairs(order) do
        if id == w.focused_block_id then
          rex.session.focus_block{ block_id = order[(i - 1 + step) % #order + 1] }
          return true
        end
      end
      return false
    end
  end
  return false
end

-- Leader M (how = "promote"), F (1) and B (-1): swap block with the master,
-- or with its neighbour along the order. Swapping two panes keeps the shape
-- and its sizes as they are.
function M.reorder(block_id, how)
  local view = rex.session.view{}
  for _, w in ipairs(view and view.windows or {}) do
    local order = read_shape(tiled_panes(w)) or {}
    for i, id in ipairs(order) do
      if id == block_id then
        local other = order[(how == "promote") and 1 or i + how]
        if not other or other == block_id then return end
        rex.session.swap_blocks{ block_id = block_id, other_block_id = other }
        rex.session.focus_block{ block_id = block_id }
        return
      end
    end
  end
end

-- An agent's pane: its program reports its status to Rex (OSC 7501), as
-- Claude does. Shells don't count, should one report too.
local shells = { fish = true, bash = true, zsh = true, sh = true }
local function is_agent(block_id)
  local ok, ps = pcall(rex.block.call, term, "program_status", { block_id = block_id })
  for _, r in ipairs(ok and ps and ps.records or {}) do
    local app = r.effective_app or r.app
    if app and not shells[app] then return true end
  end
  return false
end

-- Leader A: swap an agent's pane with the master, as M does, and focus it.
-- The first agent opened goes first; with an agent already the master, the
-- next one (in the order they were opened) takes over, so pressing it again
-- cycles through them. With one agent, already the master, it just focuses
-- it.
function M.promote_agent()
  local view = rex.session.view{}
  for _, w in ipairs(view and view.windows or {}) do
    if w.window_id == view.active_window_id then
      local order = read_shape(tiled_panes(w)) or {}
      local agents = {}
      for _, id in ipairs(order) do
        if is_agent(id) then agents[#agents + 1] = id end
      end
      if #agents == 0 then return end
      table.sort(agents)
      local pick = agents[1]
      for i, id in ipairs(agents) do
        if id == order[1] then pick = agents[i % #agents + 1] end
      end
      if pick ~= order[1] then
        rex.session.swap_blocks{ block_id = pick, other_block_id = order[1] }
      end
      rex.session.focus_block{ block_id = pick }
      return
    end
  end
end

local function active_window(sid)
  local view = rex.session.view{ session_id = sid }
  for _, w in ipairs(view and view.windows or {}) do
    if w.window_id == view.active_window_id then return w end
  end
end

-- Leader =: arrange the active window as a layout lists or, given none, in
-- its current order; at the standard sizes either way. entries is the stack
-- in reading order: a pane's label (a job's name, say), or false for an
-- unnamed pane, one Rex still calls "shell". The master stays, unless the
-- list names it; then the first agent's pane takes over, or else an unnamed
-- one. A listed pane that isn't there is opened in root -- a named one
-- labeled, its job not started -- and panes the list leaves out follow it,
-- in their order. A name listed twice counts once.
--
-- It opens panes and shapes the window in one go, at the right sizes, and
-- the watcher trusts that; see tend.
function M.arrange(sid, entries, root)
  local w = active_window(sid)
  if w and w.tiled_zoomed_block_id then
    rex.session.zoom_block{ session_id = sid, block_id = w.tiled_zoomed_block_id, zoom = false }
    w = active_window(sid)
  end
  local panes = w and tiled_panes(w) or {}
  if #panes == 0 then return end

  local order = read_shape(panes)
  if not order then
    order = {}
    for _, p in ipairs(panes) do order[#order + 1] = p.id end
    table.sort(order)
  end
  -- Pressed right after panes moved, their sizes may still disagree; then
  -- guess narrow rather than spread the stack too thin.
  local cols = window_columns(sid, panes, true)
  local label = {}
  for _, b in ipairs((rex.session.list_blocks{ session_id = sid } or {}).blocks or {}) do
    if b.label ~= "shell" then label[b.block_id] = b.label end
  end

  local master = order[1]
  local listed = {}
  for _, e in ipairs(entries or {}) do if e then listed[e] = true end end
  if label[master] and listed[label[master]] then
    local ids = {}
    for _, id in ipairs(order) do ids[#ids + 1] = id end
    table.sort(ids)
    local agent, unnamed
    for _, id in ipairs(ids) do
      if not agent and not listed[label[id] or ""] and is_agent(id) then agent = id end
      if not unnamed and not label[id] then unnamed = id end
    end
    master = agent or unnamed or master
  end

  -- The stack: each entry takes its pane, or a table standing in for the
  -- pane to open; the rest follow.
  local used, seen, stack = { [master] = true }, {}, {}
  local function take(match)
    for _, id in ipairs(order) do
      if not used[id] and match(id) then used[id] = true; return id end
    end
  end
  for _, e in ipairs(entries or {}) do
    if e == false then
      stack[#stack + 1] = take(function(id) return not label[id] end) or {}
    elseif not seen[e] and e ~= label[master] then
      seen[e] = true
      stack[#stack + 1] = take(function(id) return label[id] == e end) or { label = e }
    end
  end
  for _, id in ipairs(order) do
    if not used[id] then stack[#stack + 1] = id end
  end

  local all = { master }
  for _, s in ipairs(stack) do
    if type(s) == "table" then
      local spec = { flavor = term .. ".shell", label = s.label }
      if root then spec.options = { cwd = root } end
      local made, err = rex.session.new_split{ session_id = sid, anchor_id = master,
        direction = "horizontal", side = "after", focus = false, layout = { block = spec } }
      if err then error(err, 0) end
      s = made.block_ids[1]
    end
    all[#all + 1] = s
  end
  if #all >= 2 then build(sid, all, want_shape(#all, cols)) end
  if w.focused_block_id then
    rex.session.focus_block{ session_id = sid, block_id = w.focused_block_id }
  end
end

return M
