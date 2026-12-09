-- Rex config (~/.config/rex/init.lua). Rex doesn't watch this file: run
-- `rex config check`, then `rex config reload` (or Reload Config in the
-- palette). Theme, font and other look settings live in the app, not here;
-- see README.md.

-- Leader: ctrl+\ then a key, as in tuios. Rex's key hints list what can
-- follow. Keys get added as Nathan starts using them, not all at once.
local leader = "ctrl+[Backslash]>"

-- A key bound straight to a client action falls through to the terminal when
-- the action can't run (focus_next with one pane, session.next with one
-- session), so the leader's letter gets typed. Going through this action
-- always counts as handled; the queued client action just does nothing.
-- A named action, not a function binding: those don't fire in floating
-- panes yet.
rex.action{
  name        = "leader_do",
  title       = "Run Action Quietly",
  description = "Runs a client action and never lets its key reach the terminal.",
  category    = "Leader",
  args        = { action = "string" },
  run         = function(_, args)
    rex.client.queue(args.action)
  end,
}

local function lead(key, action)
  rex.bind(leader .. key, "leader_do", { action = action })
end

-- Emacs-style movement: f/b forward/back a pane, n/p next/previous session
-- (in sidebar order).
lead("f", "pane.focus_next")
lead("b", "pane.focus_previous")
lead("n", "session.next")
lead("p", "session.previous")

lead("z", "pane.zoom")
lead("k", "client.palette.toggle")

-- Last session. Rex has no session toggle; Navigate Back returns to the pane
-- you were in before, in any tab or session, like a browser's back button.
lead("l", "client.navigate.back")
