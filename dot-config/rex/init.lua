-- Rex config (~/.config/rex/init.lua). Rex doesn't watch this file: run
-- `rex config check`, then `rex config reload` (or Reload Config in the
-- palette). Theme, font and other look settings live in the app, not here;
-- see README.md.

-- The server runs this file with a bare environment: HOME, REX_SERVER and a
-- PATH (/usr/bin:/bin:/usr/sbin:/sbin) without rex or Homebrew.
local home = os.getenv("HOME")

-- seshi (~/.config/seshi, see its README) does the work: layout, scratch,
-- the pickers, jobs, mail. This file only binds its keys, calling into its
-- components with seshi's Rex adapter (mux), and starts its watcher. A
-- session ID of nil means the session a key was pressed in. require looks
-- beside this file, so point it at seshi too.
local seshi_dir = home .. "/.config/seshi"
package.path = seshi_dir .. "/?.lua;" .. package.path
local adapter = require("adapters.rex")
local mux     = adapter.new(rex)
local layout  = require("layout")
local scratch = require("scratch")

-- Errors reach Rex, which shows them; nil and why becomes one.
local function check(ok, err) if not ok and err then error(err, 0) end end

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

-- g: the scratch shell (seshi/scratch.lua), a float that toggles, back to
-- the pane it was shown from. The watcher hides it when it loses focus.
rex.action{
  name        = "scratch_toggle",
  title       = "Toggle Scratch Shell",
  description = "Shows the session's floating scratch shell, making it if needed, or hides it.",
  run         = function(ctx) check(scratch.toggle(mux, ctx.session_id, ctx.block_id)) end,
}
rex.bind(leader .. "g", "scratch_toggle")

-- s: the session picker, tsesh's fzf list -- the one `nh open` and tuios's
-- leader s show -- in a float (layout.float). It switches the app itself
-- (tsesh's go_to) and closes when it exits. It's told the session on
-- screen, which saves it asking Rex while the pane is still blank, and,
-- for `seshi pick go`, the pane being left and this app.
rex.action{
  name        = "session_pick",
  title       = "Switch Session or Project…",
  description = "Opens the session picker that nh open shows, in a floating pane.",
  run         = function(ctx)
    check(layout.float(mux, ctx.session_id, "sessions", {
      command = { home .. "/.config/tsesh/pick" },
      env     = { TSESH_CURRENT = mux.windows(ctx.session_id).name,
                  SESHI_FROM = ctx.block_id, SESHI_CLIENT = ctx.client_id },
    }))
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
      "sh", adapter.TOOLS_PATH, seshi_log, seshi, "pick", args.to }
    if ctx.block_id then cmd[#cmd + 1] = "--from"; cmd[#cmd + 1] = ctx.block_id end
    if ctx.client_id then cmd[#cmd + 1] = "--client"; cmd[#cmd + 1] = ctx.client_id end
    rex.exec.start(cmd, { detach = true })
  end,
}
rex.bind(leader .. "l", "session_go", { to = "back" })
rex.bind(leader .. "n", "session_go", { to = "next" })
rex.bind(leader .. "p", "session_go", { to = "prev" })

-- r: pick one of the project's .seshi/ scripts (server, tests, build ...)
-- and run it in the pane labeled with its name (seshi/jobs-pick, through
-- `seshi run`). The picker opens in the focused pane's folder, so that's
-- the project it lists, and is told that pane, to focus it again as it
-- closes.
rex.action{
  name        = "jobs_pick",
  title       = "Run a Job…",
  description = "Picks one of the project's .seshi/ scripts and runs it in its pane.",
  run         = function(ctx)
    check(layout.float(mux, ctx.session_id, "jobs", {
      command = { seshi_dir .. "/jobs-pick" },
      cwd     = mux.cwd({ id = ctx.block_id, session = ctx.session_id }),
      env     = { SESHI_FROM = ctx.block_id },
    }))
  end,
}
rex.bind(leader .. "r", "jobs_pick")

-- i: seshi mail's board, the mail between agents in every session
-- (seshi/mail-board). tab steps through the agents with mail, enter goes to
-- the agent filtered on (under all, the one a message is for). It toggles:
-- with the board open, i closes it, from the board as its esc does (back to
-- the pane it was opened from), from another pane leaving focus put.
rex.action{
  name        = "mail_board",
  title       = "Agent Mail…",
  description = "Shows the mail between agents, in every session, or closes it.",
  category    = "Session",
  run         = function(ctx)
    check(layout.float(mux, ctx.session_id, "mail", {
      toggle  = true,
      from    = ctx.block_id,
      command = { seshi_dir .. "/mail-board" },
      env     = { SESHI_FROM = ctx.block_id, SESHI_CLIENT = ctx.client_id },
    }))
  end,
}
rex.bind(leader .. "i", "mail_board")

-- seshi layout, master-stack as in tuios: seshi/watch.lua keeps every
-- window in shape (see seshi/layout.lua). Its order is the master, then
-- the stack. f and b focus the next or previous pane in that order,
-- wrapping around. m focuses the master. M swaps the focused pane with the
-- master; F and B move it one place forward or back along the order, so B
-- from the first stack spot promotes it, and F demotes the master.
-- f and b fall back to Rex's own next/previous outside a layout (one pane,
-- or focus in a floating pane).
local function focus_step(name, title, step, fallback)
  rex.action{
    name = name, title = title, category = "Layout",
    description = "Focuses the " .. (step > 0 and "next" or "previous")
      .. " pane in the layout's order: master, then the stack.",
    run  = function(ctx)
      if not layout.focus_step(mux, ctx.session_id, step) then rex.client.queue(fallback) end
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
  run  = function(ctx) layout.focus_master(mux, ctx.session_id) end,
}
local function reorder(name, title, description, how)
  rex.action{
    name = name, title = title, description = description, category = "Layout",
    run  = function(ctx)
      if ctx.block_id then layout.reorder(mux, ctx.session_id, ctx.block_id, how) end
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
  run  = function(ctx) layout.promote_agent(mux, ctx.session_id) end,
}
rex.bind(leader .. "shift+a", "layout_promote_agent")
rex.bind(leader .. "m", "layout_focus_master")
rex.bind(leader .. "shift+m", "layout_promote")
rex.bind(leader .. "shift+f", "layout_forward")
rex.bind(leader .. "shift+b", "layout_back")

-- = arranges the window as the project's .seshi/layout lists (found from
-- the focused pane's folder up), opening the panes it's missing, or with
-- no such file just puts the sizes back.
rex.action{
  name = "layout_arrange", title = "Arrange Panes by Layout", category = "Layout",
  description = "Arranges the window as the project's .seshi/layout lists, at the standard sizes.",
  run  = function(ctx)
    local dir = mux.cwd({ id = ctx.block_id, session = ctx.session_id })
    local entries, root = layout.entries(mux, dir)
    check(layout.arrange(mux, ctx.session_id, entries, root))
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
  run         = function(ctx) check(layout.new_pane(mux, ctx.session_id, ctx.block_id)) end,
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
    adapter.REX_DIR .. "/rex", script, log }, { detach = true })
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
