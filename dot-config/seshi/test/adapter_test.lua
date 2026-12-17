-- The Rex adapter against a real Rex server: test/adapter.sh's throwaway
-- (seshi test adapter), which run.lua has checked is the one this talks
-- to. Each test makes its own session in it; the server goes when the run
-- ends. Nothing shows: no app is connected to it.
--
-- They pin what the components rely on, as Rex really does it, so a Rex
-- update that changes it fails here rather than in a key: the shapes the
-- fake (test/fake.lua) copies, and what each call does.
local adapter = require("adapters.rex")
local mux = adapter.new(rex)
local T = { later = {} }

-- A new session, with one shell in the folder the tests run from. Then
-- list sessions, as every real caller does first: that attaches this
-- script to the server, and until then Rex refuses calls that name a
-- session ("stream is not attached to session").
local made = 0
local function session(t)
  made = made + 1
  local sid, err = mux.create("adapter " .. made, t.args.cwd)
  t.ok(sid, "made a session (" .. tostring(err) .. ")")
  mux.sessions()
  return sid, "adapter " .. made
end
local function first_pane(sid) return mux.panes(sid)[1] end
local function window(sid) return mux.windows(sid).list[1] end
local function tiled_ids(sid)
  local out = {}
  for _, p in ipairs(window(sid).tiled) do out[#out + 1] = p.id end
  return table.concat(out, " ")
end

-- Poll fn until it returns something, every tenth of a second, for up to
-- secs: Rex's Lua has no sleep, but rex.exec waits for the command.
local function wait_for(what, fn, secs)
  for _ = 1, (secs or 10) * 10 do
    local v = fn()
    if v then return v end
    rex.exec{ "sleep", "0.1" }
  end
  error("timed out waiting for " .. what, 0)
end
-- The screen's last non-blank lines, for a failure's message.
local function tail(p)
  local lines = {}
  for line in mux.screen(p):gmatch("[^\n]*%S[^\n]*") do lines[#lines + 1] = line end
  return table.concat(lines, " | ", math.max(1, #lines - 3))
end
local function screen_has(p, text)
  local ok, err = pcall(wait_for, "the screen to show " .. text, function()
    return mux.screen(p):find(text, 1, true)
  end)
  if not ok then error(err .. "; it shows: " .. tail(p), 0) end
end
-- A new pane is ready for typing once its shell runs: until then the
-- foreground is login, which starts it.
local SHELLS = { fish = true, bash = true, zsh = true, sh = true }
local function ready(p)
  wait_for("the shell to start", function()
    local fg = mux.process(p).foreground
    return fg and SHELLS[fg.name]
  end)
end

-- Sessions and panes --

function T.create_makes_a_named_session_with_one_shell(t)
  local sid, name = session(t)
  local found
  for _, s in ipairs(mux.sessions()) do
    if s.id == sid then found = s end
  end
  t.ok(found, "listed")
  t.eq(found.name, name)
  local panes = mux.panes(sid)
  t.eq(#panes, 1, "panes")
  t.eq(panes[1].session, sid)
  t.ok(panes[1].id:find("^block:"), "a block ID")
end

function T.windows_has_the_shape_the_fake_copies(t)
  local sid, name = session(t)
  local ws = mux.windows(sid)
  t.eq(ws.name, name)
  t.eq(#ws.list, 1, "windows")
  local w = ws.list[1]
  t.eq(w.id, ws.active, "the active window")
  t.eq(#w.tiled, 1, "tiled panes")
  t.eq(w.tiled[1].id, first_pane(sid).id)
  t.eq(w.focused, w.tiled[1].id, "focused")
  t.eq(table.concat(w.tiled[1].rect, " "), "0 0 1 1", "rect {x, y, w, h}")
  t.eq(#w.floats, 0, "floats")
  t.eq(w.zoomed, nil, "zoomed")
end

function T.its_shell_starts_in_the_folder_given(t)
  local p = first_pane(session(t))
  t.eq(wait_for("the shell's folder", function() return mux.cwd(p) end), t.args.cwd)
  t.eq(mux.cwd({ session = p.session }), nil, "no pane, no folder")
end

-- An unshown session's terminals are 80 columns (the watcher can't shape
-- one; README).
function T.size_is_columns_and_rows(t)
  local cols, rows = mux.size(first_pane(session(t)))
  t.eq(cols, 80)
  t.ok(type(rows) == "number" and rows > 0, "rows")
end

function T.process_names_the_shell_at_its_prompt(t)
  local p = first_pane(session(t))
  ready(p)
  local pr = mux.process(p)
  t.ok(pr.foreground, "foreground")
  t.eq(pr.foreground.name, "fish")
  t.eq(pr.ancestors[1] and pr.ancestors[1].name, "login", "started by login")
end

-- Typing --

function T.paste_and_enter_run_a_command(t)
  local p = first_pane(session(t))
  ready(p)
  t.ok(mux.paste(p, "printf 'pasted-%s\\n' 42"), "paste")
  mux.enter(p)
  screen_has(p, "pasted-42")
end

function T.write_sends_raw_keys(t)
  local p = first_pane(session(t))
  ready(p)
  t.ok(mux.write(p, "printf 'written-%s\\n' 7\r"), "write")
  screen_has(p, "written-7")
end

function T.screen_styled_keeps_the_colors(t)
  local p = first_pane(session(t))
  ready(p)
  mux.write(p, "printf '\\033[31mred\\033[0m\\n'\r")
  screen_has(p, "red")
  t.ok(mux.screen(p, true):find("\27[", 1, true), "styled has escapes")
  t.eq(mux.screen(p):find("\27[", 1, true), nil, "plain doesn't")
end

function T.status_and_title_are_what_agents_read(t)
  local p = first_pane(session(t))
  ready(p)
  t.eq(type(mux.status(p)), "table", "status records")
  local title = mux.title(p)
  t.ok(title == nil or type(title) == "string", "title")
end

-- jobs waits for a server's port so. nc only listens on localhost and
-- serves nothing; the port comes from the throwaway's pid, so runs don't
-- collide.
function T.ports_lists_a_listening_port(t)
  local p = first_pane(session(t))
  ready(p)
  local want = 40000 + t.args.throwaway.pid % 20000
  mux.write(p, "nc -l 127.0.0.1 " .. want .. "\r")
  local ok, port = pcall(wait_for, "a listening port", function()
    local ps = mux.ports(p)
    return ps[1] and ps[1].port
  end)
  mux.write(p, "\3")
  if not ok then error(port .. "; the screen shows: " .. tail(p), 0) end
  t.eq(port, want)
end

-- Arranging --

function T.split_adds_a_labeled_pane_right_of_the_anchor(t)
  local sid = session(t)
  local a = first_pane(sid).id
  local b, err = mux.split(sid, a, { label = "right", cwd = t.args.cwd, focus = false })
  t.ok(b, "split (" .. tostring(err) .. ")")
  t.eq(tiled_ids(sid), a .. " " .. b, "tree order")
  local w = window(sid)
  t.ok(w.tiled[2].rect[1] > w.tiled[1].rect[1], "to the right")
  t.eq(w.focused, a, "focus stays")
  local labels = {}
  for _, p in ipairs(mux.panes(sid)) do labels[p.id] = p.label end
  t.eq(labels[b], "right")
  local none, why = mux.split(sid, "block:nope", { label = "x" })
  t.eq(none, nil, "a bad anchor")
  t.ok(why, "says why")
end

function T.focus_moves_focus(t)
  local sid = session(t)
  local a = first_pane(sid).id
  local b = mux.split(sid, a, { label = "b" })
  mux.focus(sid, b)
  t.eq(window(sid).focused, b)
  mux.focus(sid, a)
  t.eq(window(sid).focused, a)
end

function T.swap_trades_places(t)
  local sid = session(t)
  local a = first_pane(sid).id
  local b = mux.split(sid, a, { label = "b" })
  mux.swap(sid, a, b)
  t.eq(tiled_ids(sid), b .. " " .. a)
end

-- layout builds its shapes so: a stack pane moved below the one above it.
function T.move_puts_a_pane_beside_another(t)
  local sid = session(t)
  local a = first_pane(sid).id
  local b = mux.split(sid, a, { label = "b" })
  local c = mux.split(sid, b, { label = "c" })
  mux.move(sid, c, b, "vertical", "after", 0.5)
  local rect = {}
  for _, p in ipairs(window(sid).tiled) do rect[p.id] = p.rect end
  t.eq(rect[c][1], rect[b][1], "same column")
  t.ok(rect[c][2] > rect[b][2], "below")
  t.ok(math.abs(rect[c][4] - 0.5) < 0.01, "half the height")
end

function T.zoom_and_unzoom(t)
  local sid = session(t)
  local a = first_pane(sid).id
  mux.split(sid, a, { label = "b" })
  mux.zoom(sid, a, true)
  t.eq(window(sid).zoomed, a)
  mux.zoom(sid, a, false)
  t.eq(window(sid).zoomed, nil)
end

-- Floats --

function T.a_float_opens_focused_hides_shows_and_closes(t)
  local sid = session(t)
  local ok, err = mux.float(sid, { 0.1, 0.1, 0.8, 0.8 }, { label = "fl", cwd = t.args.cwd })
  t.ok(ok, "float (" .. tostring(err) .. ")")
  local w = window(sid)
  t.eq(#w.floats, 1, "floats")
  local fl = w.floats[1]
  t.eq(fl.state, "normal")
  t.eq(fl.panes[1].label, "fl")
  t.eq(w.focused, fl.panes[1].id, "focused")
  mux.set_float(sid, fl.id, "minimized")
  t.eq(window(sid).floats[1].state, "minimized")
  mux.set_float(sid, fl.id, "normal", true)
  t.eq(window(sid).floats[1].state, "normal", "shown again")
  t.eq(window(sid).focused, fl.panes[1].id, "and focused")
  mux.close_float(sid, fl.id)
  t.eq(#window(sid).floats, 0, "closed")
end

-- The pickers run so: a command alone, on the tools' PATH, with env.
function T.a_float_command_runs_with_its_env(t)
  local sid = session(t)
  local ok, err = mux.float(sid, { 0.2, 0.2, 0.5, 0.5 }, { label = "cmd",
    command = { "sh", "-c", 'printf "cmd-%s-%s\\n" "$SESHI_T" "$(command -v jq >/dev/null && echo jq)"; sleep 30' },
    env = { SESHI_T = "ok" } })
  t.ok(ok, "float (" .. tostring(err) .. ")")
  local p = { id = window(sid).floats[1].panes[1].id, session = sid }
  screen_has(p, "cmd-ok-jq")
end

-- The app --

function T.show_without_an_app_says_so(t)
  local sid = session(t)
  local ok, why = mux.show(sid)
  t.eq(ok, nil)
  t.eq(why, "no Rex app is connected")
end

-- Where seshi keeps things --

-- The throwaway's own: adapter.sh gives it XDG_STATE_HOME.
function T.state_dir_is_the_throwaways(t)
  t.ok(mux.state_dir():find("/test-rex.", 1, true), mux.state_dir())
end

function T.fs_reads_writes_lists_and_locks(t)
  local dir = mux.state_dir() .. "/fs"
  mux.fs.mkdir(dir)
  mux.fs.write(dir .. "/a", "hello")
  t.eq(mux.fs.read(dir .. "/a"), "hello")
  t.eq(mux.fs.read(dir .. "/none"), nil)
  t.eq(table.concat(mux.fs.list(dir), " "), "a")
  t.ok(mux.fs.exists(dir .. "/a"), "exists")
  t.eq(mux.fs.executable(dir .. "/a"), false, "not executable")
  t.eq(mux.fs.executable(dir), false, "a folder isn't")
  t.ok(mux.fs.lock(dir .. "/lock"), "locked")
  t.eq(mux.fs.lock(dir .. "/lock"), false, "only once")
  mux.fs.unlock(dir .. "/lock")
  t.ok(mux.fs.lock(dir .. "/lock"), "free again")
  mux.fs.remove(dir .. "/a")
  t.eq(mux.fs.exists(dir .. "/a"), false, "removed")
end

-- A script run outside any pane has no caller.
function T.caller_is_nil_outside_a_pane(t)
  t.eq(mux.caller(), nil)
end

-- Events and timers: handlers run once this script gives Rex back its
-- loop, so these set things up now and check in T.later.

local seen, timer_fired, later_sid = {}, false, nil
function T.events_and_timers_are_set_up(t)
  mux.sessions()
  mux.on("view", function(ev) if ev.session then seen[ev.session] = true end end)
  mux.after(0.2, function() timer_fired = true end)
  -- Made after attaching: its changes still reach the handler.
  local sid = session(t)
  local a = first_pane(sid).id
  local b = mux.split(sid, a, { label = "b" })
  mux.focus(sid, b)
  later_sid = sid
end
function T.later.a_view_change_reaches_the_handler(t)
  t.ok(later_sid and seen[later_sid], "a view event for the session")
end
function T.later.after_fires(t)
  t.ok(timer_fired, "the timer ran")
end

return T
