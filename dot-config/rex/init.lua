-- Rex config (~/.config/rex/init.lua). Rex doesn't watch this file: run
-- `rex config check`, then `rex config reload` (or Reload Config in the
-- palette). Theme, font and other look settings live in the app, not here;
-- see README.md.

-- The server runs this file with a bare environment: HOME, REX_SERVER and a
-- PATH (/usr/bin:/bin:/usr/sbin:/sbin) without rex or Homebrew. Rex keeps the
-- server's own rex in this folder, so commands started from here use it.
local home    = os.getenv("HOME")
local rex_dir = home .. "/Library/Application Support/com.superlogical.rex"
  .. "/RexServer/Versions/Current/Rex Server.app/Contents/MacOS"

-- seshi (~/.config/seshi, see its README) holds the layout, jobs and watcher
-- code; this file binds its keys. require looks beside this file, so point
-- it there too.
local seshi_dir = home .. "/.config/seshi"
package.path = seshi_dir .. "/?.lua;" .. package.path

-- Leader: ctrl+\ then a key, as in tuios. Keys get added as Nathan starts
-- using them, not all at once. A key sequence, not a key mode: a once mode
-- stays open after a key it doesn't bind, and its hints panel lists every
-- binding, catch-alls below included. A sequence's hints start collapsed.
local leader = "ctrl+[Backslash]>"

-- A key bound straight to a client action falls through to the terminal when
-- the action can't run (focus_next with one pane, session.next with one
-- session), so the leader's letter gets typed. Going through this action
-- always counts as handled; the queued client action just does nothing.
-- Without an action it does nothing at all. A named action, not a function
-- binding: those don't fire in floating panes yet.
rex.action{
  name        = "leader_do",
  title       = "Run Action Quietly",
  description = "Runs a client action, or nothing, and never lets its key reach the terminal.",
  category    = "Leader",
  args        = { action = "string?" },
  run         = function(_, args)
    if args.action then rex.client.queue(args.action) end
  end,
}

local function lead(key, action)
  rex.bind(leader .. key, "leader_do", { action = action })
end

lead("z", "pane.zoom")
lead("k", "client.palette.toggle")

-- Scratch: a floating shell labeled "scratch", one per session, made on
-- first use in the focused pane's directory. g shows and focuses it, and
-- hides it (minimized, still running) when it already has focus.
local function pane_dir(block_id)
  local r = block_id and rex.block.call("com.superlogical.terminal", "pwd", { block_id = block_id })
  if not (r and r.pwd) then return nil end
  -- pwd is a URL such as file://host/Users/nathan/x%20y
  local path = r.pwd:gsub("^file://[^/]*", "")
  return (path:gsub("%%(%x%x)", function(h) return string.char(tonumber(h, 16)) end))
end

-- The session's floating pane with this label, and its layer.
local function find_float(label)
  local view = rex.session.view{}
  for _, w in ipairs(view and view.windows or {}) do
    for _, layer in ipairs(w.layers or {}) do
      for _, b in ipairs(layer.kind == "floating" and layer.blocks or {}) do
        if b.label == label then return layer, b end
      end
    end
  end
end

rex.action{
  name        = "scratch_toggle",
  title       = "Toggle Scratch Shell",
  description = "Shows the session's floating scratch shell, making it if needed, or hides it.",
  run         = function(ctx)
    local layer, block = find_float("scratch")
    if not layer then
      local spec = { flavor = "com.superlogical.terminal.shell", label = "scratch" }
      local dir = pane_dir(ctx.block_id)
      if dir then spec.options = { cwd = dir } end
      local _, err = rex.session.new_layer{
        bounds = { 0.1, 0.1, 0.8, 0.8 }, layout = { block = spec }, focus = true,
      }
      if err then error(err, 0) end
    elseif layer.state ~= "minimized" and block.block_id == ctx.block_id then
      rex.session.set_layer_state{ layer_id = layer.layer_id, state = "minimized" }
    else
      rex.session.set_layer_state{ layer_id = layer.layer_id, state = "normal", focus = true }
    end
  end,
}
rex.bind(leader .. "g", "scratch_toggle")
-- Hiding scratch when it loses focus lives in seshi/watch.lua (below).

-- Session picker: leader s runs tsesh's picker -- the fzf list `nh open` and
-- tuios's leader s show, colors and all -- in a floating pane sized like
-- tuios's popup (64 columns, 80% tall). The picker switches the app itself
-- (tsesh's go_to), and the pane closes when it exits. It starts with no
-- shell, for speed, so it's given what a shell would supply: a PATH with
-- jq, zoxide, fzf and rex, and the locale (so ties sort as in a terminal).
-- It's also told the session on screen, which saves it asking Rex while
-- the pane is still blank.
local pick_columns = 64
local pick_path = rex_dir .. ":/opt/homebrew/bin:/usr/bin:/bin:/usr/sbin:/sbin"

-- The active window's width in columns: a tiled pane's columns over its
-- share of the window's width. Panes count columns; layers use fractions.
local function window_columns(view)
  local function leaf(node)
    if type(node) ~= "table" then return nil end
    if node.block_id then return node end
    for k, v in pairs(node) do
      local found = k ~= "rect" and leaf(v)
      if found then return found end
    end
  end
  for _, w in ipairs(view and view.windows or {}) do
    for _, layer in ipairs(w.window_id == view.active_window_id and w.layers or {}) do
      local node = layer.kind == "tiled" and leaf(layer.layout)
      if node then
        local ok, size = pcall(rex.block.call, "com.superlogical.terminal", "size",
          { block_id = node.block_id })
        if ok and size and size.columns then return size.columns / node.rect[3] end
      end
    end
  end
end

rex.action{
  name        = "session_pick",
  title       = "Switch Session or Project…",
  description = "Opens the session picker that nh open shows, in a floating pane.",
  run         = function(ctx)
    local view = rex.session.view{}
    local cols = window_columns(view)
    local w = cols and math.min(pick_columns / cols, 0.9) or 0.4
    local _, err = rex.session.new_layer{
      bounds = { (1 - w) / 2, 0.1, w, 0.8 },
      layout = { block = {
        flavor  = "com.superlogical.terminal.shell",
        label   = "sessions",
        options = {
          -- Not a login session: that prints macOS's "Last login: ..."
          -- banner, which flashes in the pane before fzf draws.
          shell   = "none",
          login   = false,
          command = { home .. "/.config/tsesh/pick" },
          env     = {
            PATH          = pick_path,
            LANG          = "en_US.UTF-8",
            TSESH_CURRENT = view and view.label,
            -- For `seshi pick go` (below): the pane being left, and this app.
            SESHI_FROM    = ctx.block_id,
            SESHI_CLIENT  = ctx.client_id,
          },
        },
      } },
      focus = true,
    }
    if err then error(err, 0) end
  end,
}
rex.bind(leader .. "s", "session_pick")

-- Every switch by key -- s above; l, the session you were in last; n and
-- p, the next and previous in sidebar order (as f and b are for panes) --
-- goes through `seshi pick` (seshi/pick.lua). It notes the session you're
-- leaving and the pane you were on, which is what l and the picker's
-- recency order come from, and lands you on the pane you left in the next
-- session, or else its master. Rex's own Navigate Back and Next Session
-- don't do either. It runs in the background, so the key returns at once,
-- and asks this app to show the session; its errors go to the watcher's log.
local seshi     = seshi_dir .. "/bin/seshi"
local seshi_log = home .. "/Library/Logs/seshi-watch.log"
rex.action{
  name        = "session_go",
  title       = "Go to Session",
  description = "Goes to the last, next or previous session, landing on the pane you left there.",
  category    = "Session",
  args        = { to = "string" },
  run         = function(ctx, args)
    local cmd = { "sh", "-c", 'export PATH="$1"; log=$2; shift 2; exec "$@" 2>>"$log"',
      "sh", pick_path, seshi_log, seshi, "pick", args.to }
    if ctx.block_id then cmd[#cmd + 1] = "--from"; cmd[#cmd + 1] = ctx.block_id end
    if ctx.client_id then cmd[#cmd + 1] = "--client"; cmd[#cmd + 1] = ctx.client_id end
    rex.exec.start(cmd, { detach = true })
  end,
}
rex.bind(leader .. "l", "session_go", { to = "back" })
rex.bind(leader .. "n", "session_go", { to = "next" })
rex.bind(leader .. "p", "session_go", { to = "prev" })

-- seshi jobs: leader r picks one of the project's .seshi/ scripts (server,
-- tests, build ...) and runs it in the pane labeled with its name, through
-- seshi/jobs.lua; see seshi/jobs-pick. The picker opens in the focused
-- pane's folder, so that's the project it lists, and is set up like the
-- session picker.
rex.action{
  name        = "jobs_pick",
  title       = "Run a Job…",
  description = "Picks one of the project's .seshi/ scripts and runs it in its pane.",
  run         = function(ctx)
    local cols = window_columns(rex.session.view{})
    local w = cols and math.min(56 / cols, 0.9) or 0.4
    local options = {
      shell = "none", login = false, command = { seshi_dir .. "/jobs-pick" },
      env   = { PATH = pick_path, LANG = "en_US.UTF-8" },
    }
    options.cwd = pane_dir(ctx.block_id)
    local _, err = rex.session.new_layer{
      bounds = { (1 - w) / 2, 0.2, w, 0.5 },
      layout = { block = { flavor = "com.superlogical.terminal.shell", label = "jobs", options = options } },
      focus  = true,
    }
    if err then error(err, 0) end
  end,
}
rex.bind(leader .. "r", "jobs_pick")

-- seshi mail's board: leader i shows the mail between agents in every
-- session (seshi/mail-board). tab steps through the agents with mail, enter
-- goes to the agent filtered on (under all, the one a message is for). Set
-- up like the session picker, a little wider for the preview. It toggles:
-- with the board open, leader i closes it. On the board, that's an esc, so
-- it leaves as esc does, back to the pane it was opened from; from another
-- pane, the board's layer just closes and focus stays put.
local board_columns = 72
rex.action{
  name        = "mail_board",
  title       = "Agent Mail…",
  description = "Shows the mail between agents, in every session, or closes it.",
  category    = "Session",
  run         = function(ctx)
    local layer, block = find_float("mail")
    if layer and block.block_id == ctx.block_id then
      rex.block.call("com.superlogical.terminal", "write", { block_id = block.block_id, data = "\27" })
      return
    elseif layer then
      rex.session.close_layer{ layer_id = layer.layer_id }
      return
    end
    local cols = window_columns(rex.session.view{})
    local w = cols and math.min(board_columns / cols, 0.9) or 0.5
    local _, err = rex.session.new_layer{
      bounds = { (1 - w) / 2, 0.1, w, 0.8 },
      layout = { block = {
        flavor  = "com.superlogical.terminal.shell",
        label   = "mail",
        options = {
          shell   = "none",
          login   = false,
          command = { seshi_dir .. "/mail-board" },
          env     = {
            PATH         = pick_path,
            LANG         = "en_US.UTF-8",
            SESHI_FROM   = ctx.block_id,
            SESHI_CLIENT = ctx.client_id,
          },
        },
      } },
      focus = true,
    }
    if err then error(err, 0) end
  end,
}
rex.bind(leader .. "i", "mail_board")

-- seshi layout, master-stack as in tuios: seshi/watch.lua keeps every
-- window in shape (see seshi/layout.lua). Its order is the master, then the stack. f and b focus
-- the next or previous pane in that order, wrapping around. m focuses the
-- master. M swaps the focused pane with the master; F and B move it one
-- place forward or back along the order, so B from the first stack spot
-- promotes it, and F demotes the master.
local layout = require("layout")
-- f and b fall back to Rex's own next/previous outside a layout (one pane,
-- or focus in a floating pane).
local function focus_step(name, title, step, fallback)
  rex.action{
    name = name, title = title, category = "Layout",
    description = "Focuses the " .. (step > 0 and "next" or "previous")
      .. " pane in the layout's order: master, then the stack.",
    run  = function()
      if not layout.focus_step(step) then rex.client.queue(fallback) end
    end,
  }
end
focus_step("layout_focus_next", "Focus Next Pane in Layout", 1, "pane.focus_next")
focus_step("layout_focus_previous", "Focus Previous Pane in Layout", -1, "pane.focus_previous")
rex.bind(leader .. "f", "layout_focus_next")
rex.bind(leader .. "b", "layout_focus_previous")
rex.action{
  name = "layout_focus_master", title = "Focus Master Pane", category = "Layout",
  description = "Focuses the master pane of the layout.",
  run  = function() layout.focus_master() end,
}
local function reorder(name, title, description, how)
  rex.action{
    name = name, title = title, description = description, category = "Layout",
    run  = function(ctx)
      if ctx.block_id then layout.reorder(ctx.block_id, how) end
    end,
  }
end
reorder("layout_promote", "Make Pane the Master",
  "Swaps the focused pane with the master.", "promote")
reorder("layout_forward", "Move Pane Forward",
  "Moves the focused pane one place later in the layout: master, then the stack.", 1)
reorder("layout_back", "Move Pane Back",
  "Moves the focused pane one place earlier in the layout, up to the master spot.", -1)
-- A promotes an agent's pane (Claude's, say) and focuses it; again, the
-- next agent.
rex.action{
  name = "layout_promote_agent", title = "Make an Agent's Pane the Master", category = "Layout",
  description = "Promotes the next agent's pane to the master spot and focuses it.",
  run  = function() layout.promote_agent() end,
}
rex.bind(leader .. "shift+a", "layout_promote_agent")
rex.bind(leader .. "m", "layout_focus_master")
rex.bind(leader .. "shift+m", "layout_promote")
rex.bind(leader .. "shift+f", "layout_forward")
rex.bind(leader .. "shift+b", "layout_back")

-- = arranges the window as the project's .seshi/layout lists (layout.lua's
-- arrange), opening the panes it's missing, or with no such file just puts
-- the sizes back. The file is the stack in reading order, one pane a line:
-- a pane's label (a job's name, say) or - for an unnamed pane; # starts a
-- comment. The project is found from the focused pane's folder up.
local function layout_entries(dir)
  while dir do
    local path = dir .. "/.seshi/layout"
    local r = rex.exec{ "cat", path }
    if r and r.ok then
      local entries = {}
      for line in r.stdout:gmatch("[^\n]+") do
        local item = line:gsub("#.*", ""):match("^%s*(.-)%s*$")
        if item == "-" then entries[#entries + 1] = false
        elseif item ~= "" then entries[#entries + 1] = item end
      end
      return entries, dir
    end
    dir = dir:match("^(.+)/[^/]+$")
  end
end
rex.action{
  name = "layout_arrange", title = "Arrange Panes by Layout", category = "Layout",
  description = "Arranges the window as the project's .seshi/layout lists, at the standard sizes.",
  run  = function(ctx)
    local entries, root = layout_entries(pane_dir(ctx.block_id))
    layout.arrange(ctx.session_id, entries, root)
  end,
}
rex.bind(leader .. "[Equal]", "layout_arrange")

-- c opens a pane in the focused pane's folder, as tuios's does; it joins the
-- end of the stack. x closes the focused pane (so does exiting its shell).
rex.action{
  name        = "pane_new",
  title       = "New Pane Here",
  description = "Opens a pane in the focused pane's folder, at the end of the layout's stack.",
  category    = "Layout",
  run         = function(ctx)
    local spec = { flavor = "com.superlogical.terminal.shell" }
    local dir = pane_dir(ctx.block_id)
    if dir then spec.options = { cwd = dir } end
    local _, err = rex.session.new_split{
      anchor_id = ctx.block_id, direction = "horizontal", side = "after",
      layout = { block = spec }, focus = true,
    }
    if err then error(err, 0) end
  end,
}
rex.bind(leader .. "c", "pane_new")
lead("x", "pane.close")

-- seshi's watcher: event handlers only run in a long-lived `rex do` script,
-- so loading this file (re)starts seshi/watch.lua, stopping the one from
-- the last load first. `rex config check` runs this too; harmless, the new
-- watcher does the same job.
do
  local script = seshi_dir .. "/watch.lua"
  local log    = home .. "/Library/Logs/seshi-watch.log"
  rex.exec{ "pkill", "-f", script }
  rex.exec.start({ "sh", "-c", 'exec "$0" --autostart=false do "$1" --all >>"$2" 2>&1',
    rex_dir .. "/rex", script, log }, { detach = true })
end

-- Keep last. Rex types a key the sequence doesn't bind into the shell, and
-- has no catch-all binding, so every other letter and digit, shifted or
-- not, and a few common keys are bound to do nothing.
for k in ("abcdefghijklmnopqrstuvwxyz0123456789"):gmatch(".") do
  for _, key in ipairs{ k, "shift+" .. k } do
    if #rex.bindings{ key = leader .. key } == 0 then
      rex.bind(leader .. key, "leader_do")
    end
  end
end
for _, k in ipairs{ "space", "enter", "tab", "backspace" } do
  rex.bind(leader .. k, "leader_do")
end
