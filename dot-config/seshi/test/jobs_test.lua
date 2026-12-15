local jobs = require("jobs")
local cli = require("cli")
local fake = require("fake")
local T = {}

local ROOT = "/p/app"

-- The fish hook (fish/conf.d/seshi-run.fish), a moment after a line is
-- typed: it takes the pane's handoff and reports the run as started --
-- working, or for a job with a ready line, idle "run N started: LINE" --
-- and the pane is busy until done(). Ctrl-C brings the prompt back after
-- the pane's needs (1 by default). A pane with no_hook has a shell without
-- the hook.
local function hook(f)
  return function(q, data)
    if data == "\3" then
      q.interrupts = (q.interrupts or 0) + 1
      if q.interrupts >= (q.needs or 1) then q.fg, q.ancestors = nil, nil end
      return
    end
    if q.no_hook or data:sub(-1) ~= "\r" then return end
    f.after(0.1, function()
      local path = "/state/seshi/run/" .. q.id
      local body = f.files[path]
      if not body then return end
      f.files[path] = nil
      q.handoff, q.run = body, body:match("^(%d+)")
      local line = body:match("\n(.*)$")
      q.fg, q.ancestors = "sh", { "fish" }
      if body:match("^%d+ server\n") then
        q.records = { { id = "seshi-run", state = "idle", msg = "run " .. q.run .. " started: " .. line } }
      else
        q.records = { { id = "seshi-run", state = "working", msg = line } }
      end
      f.fire("status", { pane = q.id })
    end)
  end
end

-- The job in pane q ends with code, as the hook reports it.
local function done(f, q, code)
  q.fg, q.ancestors = nil, nil
  q.records = { { id = "seshi-run", state = "idle", msg = "run " .. q.run .. " exited " .. code } }
  f.fire("status", { pane = q.id })
end

-- A project at ROOT with .seshi/ scripts (name to text; test by default),
-- an agent calling from ROOT, and job panes (a pane labeled test by
-- default), each at its prompt in ROOT unless said. Returns the fake and
-- the first job pane.
local function world(scripts, panes)
  local f = fake.new()
  f.home = "s1"
  f.add_session("s1", "app")
  f.me = "agent"
  f.add_pane{ id = "agent", session = "s1", cwd = ROOT, fg = "claude" }
  f.add_window{ id = "w1", session = "s1", active = true, focused = "agent",
    panes = { { id = "agent", rect = { 0, 0, 1, 1 } } } }
  f.dirs[ROOT .. "/.seshi"] = true
  for name, body in pairs(scripts or { test = "#!/bin/sh\nmix test \"$@\"\n" }) do
    f.files[ROOT .. "/.seshi/" .. name] = body
    f.executable[ROOT .. "/.seshi/" .. name] = true
  end
  local first
  for _, p in ipairs(panes or { { id = "test", label = "test" } }) do
    p.session, p.cwd = "s1", p.cwd or ROOT
    p.on_write = hook(f)
    f.add_pane(p)
    first = first or p
  end
  return f, first
end

-- What was written to a pane, in order: each typed line, unwrapped from
-- its bracketed paste and Enter, or the raw bytes.
local function written(f, pane)
  local out = {}
  for _, o in ipairs(f.ops_of("write")) do
    if o.pane == pane then out[#out + 1] = o.data:match("^\27%[200~(.*)\27%[201~\r$") or o.data end
  end
  return out
end

function T.run_types_the_job_and_exits_with_its_status(t)
  local f, q = world()
  jobs.run(f, { name = "test" })
  t.eq(written(f, "test")[1], ".seshi/test")
  f.tick(1)
  t.eq(f.stopped, nil, "still waiting")
  t.eq(q.handoff, "1000\n.seshi/test", "the hook's handoff")
  done(f, q, 3)
  t.eq(f.stopped, 3, "its status")
  t.eq(f.out[1], "test exited 3")
end

function T.run_quotes_its_arguments_and_cds_to_the_root(t)
  local f = world(nil, { { id = "test", label = "test", cwd = ROOT .. "/lib" } })
  jobs.run(f, { name = "test", args = { "a b", "it's" } })
  t.eq(written(f, "test")[1], "cd '/p/app'; and .seshi/test 'a b' 'it\\'s'")
end

function T.run_finds_the_project_above_the_callers_folder(t)
  local f = world()
  f.pane("agent").cwd = ROOT .. "/lib/deep"
  jobs.run(f, { name = "test" })
  t.eq(written(f, "test")[1], ".seshi/test")
  local g = world()
  jobs.run(g, { name = "test", dir = ROOT .. "/lib" })
  t.eq(written(g, "test")[1], ".seshi/test", "or from --dir")
end

function T.run_refuses_a_job_the_project_lacks(t)
  local f = world()
  jobs.run(f, { name = "build" })
  t.eq(f.stopped, 1)
  t.has(f.errs[1], "no .seshi/build in /p/app or above. Agents: ask Nathan")
end

function T.run_refuses_a_script_that_cant_run(t)
  local f = world()
  f.executable[ROOT .. "/.seshi/test"] = nil
  jobs.run(f, { name = "test" })
  t.eq(f.stopped, 1)
  t.has(f.errs[1], "isn't executable")
end

function T.run_refuses_the_layout_and_shell_names(t)
  for _, name in ipairs{ "layout", "shell" } do
    local f = world{ [name] = "#!/bin/sh\n" }
    jobs.run(f, { name = name })
    t.eq(f.stopped, 1, name)
    t.has(f.errs[1], name .. " can't be a job")
    t.eq(#f.ops, 0, name .. ": did nothing")
  end
  local f = world()
  jobs.run(f, { name = "../x" })
  t.has(f.errs[1], "a job's name is letters, digits")
end

function T.run_refuses_a_ready_line_it_cant_read(t)
  local f = world{ web = "# seshi: ready=soon\n" }
  jobs.run(f, { name = "web" })
  t.eq(f.stopped, 1)
  t.has(f.errs[1], "ready must be start, port, port:N or text:TEXT")
end

function T.run_opens_a_pane_for_a_job_without_one(t)
  local f = world(nil, {})
  jobs.run(f, { name = "test" })
  local s = f.ops_of("split")[1]
  t.eq(s.label, "test")
  t.eq(s.cwd, ROOT)
  t.eq(s.anchor, "agent", "beside the active window's first pane")
  t.eq(s.focus, false, "focus")
  f.pane("new1").on_write = hook(f)
  f.tick(0.3)
  t.eq(written(f, "new1")[1], ".seshi/test")
end

function T.run_restarts_a_busy_pane(t)
  local f = world(nil, { { id = "test", label = "test", fg = "python3", ancestors = { "fish" } } })
  jobs.run(f, { name = "test" })
  f.tick(0.3)
  local w = written(f, "test")
  t.eq(w[1], "\3", "Ctrl-C first")
  t.eq(w[2], ".seshi/test", "then the job")
end

function T.run_interrupts_erlang_twice(t)
  local f = world(nil, { { id = "test", label = "test", fg = "beam.smp", needs = 2 } })
  jobs.run(f, { name = "test" })
  f.tick(1)
  local w = written(f, "test")
  t.eq(w[1], "\3")
  t.eq(w[2], "\3", "a second Ctrl-C")
  t.eq(w[3], ".seshi/test")
end

function T.stop_interrupts_and_says_so(t)
  local f = world(nil, { { id = "test", label = "test", fg = "python3", ancestors = { "fish" } } })
  jobs.run(f, { name = "test", stop = true })
  t.eq(f.handlers("status"), 0, "nothing to wait for")
  f.tick(0.3)
  t.eq(f.stopped, 0)
  t.eq(f.out[1], "test stopped")
  t.eq(#written(f, "test"), 1, "only the Ctrl-C")
end

function T.stop_with_nothing_running_or_no_pane_says_so(t)
  local f = world()
  jobs.run(f, { name = "test", stop = true })
  t.eq(f.stopped, 0)
  t.eq(f.out[1], "nothing was running in the test pane")
  local g = world(nil, {})
  jobs.run(g, { name = "test", stop = true })
  t.eq(g.stopped, 0)
  t.eq(g.out[1], "there's no test pane")
end

function T.stop_gives_up_when_ctrl_c_doesnt_take(t)
  local f = world(nil, { { id = "test", label = "test", fg = "vim", needs = 99 } })
  jobs.run(f, { name = "test", stop = true })
  f.tick(31)
  t.eq(f.stopped, 1)
  t.has(f.errs[1], "test is still running 30s after Ctrl-C (vim)")
end

function T.ready_start_is_up_once_started(t)
  local f, q = world({ stay = "#!/usr/bin/env fish\n# seshi: ready=start\n" }, { { id = "stay", label = "stay" } })
  jobs.run(f, { name = "stay" })
  f.tick(0.3)
  t.eq(f.stopped, 0)
  t.eq(f.out[1], "stay is up")
  t.eq(q.handoff, "1000 server\n.seshi/stay", "marked as one that keeps running")
end

function T.ready_port_is_up_once_it_listens_there(t)
  local f, q = world({ web = "# seshi: ready=port:8765\n" }, { { id = "web", label = "web" } })
  jobs.run(f, { name = "web" })
  f.tick(0.3)
  q.ports = { 9000 }
  f.fire("ports", { pane = "web" })
  t.eq(f.stopped, nil, "another port")
  q.ports = { 9000, 8765 }
  f.fire("ports", { pane = "web" })
  t.eq(f.stopped, 0)
  t.eq(f.out[1], "web is up")
end

function T.ready_text_waits_for_new_text(t)
  local f, q = world({ web = "# seshi: ready=text:Running\n" },
    { { id = "web", label = "web", text = "Running (the last run)" } })
  jobs.run(f, { name = "web" })
  f.tick(1)
  t.eq(f.stopped, nil, "old text doesn't count")
  q.text = q.text .. "\nRunning on :4000"
  f.tick(0.5)
  t.eq(f.stopped, 0)
end

function T.a_ready_job_that_exits_first_fails(t)
  local f, q = world({ web = "# seshi: ready=port\n" }, { { id = "web", label = "web" } })
  jobs.run(f, { name = "web" })
  f.tick(0.3)
  done(f, q, 0)
  t.eq(f.stopped, 1)
  t.has(f.errs[1], "web exited with status 0 before it was up")
end

function T.no_start_report_is_125(t)
  local f = world(nil, { { id = "test", label = "test", no_hook = true } })
  jobs.run(f, { name = "test" })
  f.tick(5.1)
  t.eq(f.stopped, 125)
  t.has(f.errs[1], "didn't report the start")
  t.eq(f.files["/state/seshi/run/test"], nil, "the handoff is cleared")
end

function T.a_timeout_is_124(t)
  local f = world()
  jobs.run(f, { name = "test", timeout = "2" })
  f.tick(2.1)
  t.eq(f.stopped, 124)
  t.has(f.errs[1], "timed out after 2s; test is still running")
end

function T.no_wait_returns_once_typed_and_leaves_the_handoff(t)
  local f = world(nil, { { id = "test", label = "test", no_hook = true } })
  jobs.run(f, { name = "test", wait = false })
  t.eq(f.stopped, 0)
  t.eq(f.out[1], "test started")
  t.eq(f.files["/state/seshi/run/test"], "1000\n.seshi/test", "for the hook")
end

function T.a_lost_status_is_126(t)
  local f, q = world()
  jobs.run(f, { name = "test" })
  f.tick(0.3)
  q.records = {}
  f.fire("status", { pane = "test" })
  t.eq(f.stopped, 126)
end

function T.run_never_reuses_the_last_run_number(t)
  local f, q = world()
  q.records = { { id = "seshi-run", state = "idle", msg = "run 1000 exited 0" } }
  jobs.run(f, { name = "test" })
  f.tick(0.3)
  t.eq(q.run, "1001")
end

function T.two_panes_with_one_name_are_refused(t)
  local f = world(nil, { { id = "test", label = "test" }, { id = "test2", label = "test" } })
  jobs.run(f, { name = "test" })
  t.eq(f.stopped, 1)
  t.has(f.errs[1], "more than one pane is labeled test")
end

function T.list_shows_each_job_and_its_pane(t)
  local f = world({
    test = "#!/bin/sh\n", web = "#!/bin/sh\n", count = "#!/bin/sh\n# seshi: args=[N]\n",
    layout = "web\n", README = "notes",
  }, { { id = "test", label = "test" }, { id = "web", label = "web", fg = "python3", ancestors = { "fish" } } })
  f.executable[ROOT .. "/.seshi/README"] = nil
  local list = jobs.list(f, ROOT .. "/lib")
  t.eq(#list, 3, "jobs (not the layout file, nor what can't run)")
  t.eq(list[1].name .. " " .. list[1].state .. " " .. list[1].takes, "count none [N]")
  t.eq(list[2].name .. " " .. list[2].state, "test idle")
  t.eq(list[3].name .. " " .. list[3].state .. " " .. list[3].program, "web running python3")
  local none, why = jobs.list(f, "/elsewhere")
  t.eq(none, nil)
  t.has(why, "no .seshi/ folder in /elsewhere")
end

function T.cli_run_takes_options_before_the_name_and_words_after(t)
  local f = world()
  cli.run(f, { "run", "--timeout", "5", "test", "--trace", "a b" })
  t.eq(written(f, "test")[1], ".seshi/test '--trace' 'a b'")
  f.tick(5.1)
  t.eq(f.stopped, 124, "--timeout")
  local g = world()
  cli.run(g, { "run", "--no-wait", "test" })
  t.eq(g.out[1], "test started")
  local h = world()
  cli.run(h, { "stop", "test", "extra" })
  t.eq(h.stopped, 1, "stop takes no arguments")
end

function T.cli_jobs_prints_a_row_per_job(t)
  local f = world({ test = "#!/bin/sh\n", count = "# seshi: args=[N]\n" },
    { { id = "test", label = "test", fg = "mix", ancestors = { "fish" } } })
  cli.run(f, { "jobs" })
  t.eq(f.stopped, 0)
  t.eq(f.out[1], "count\tnone\t[N]\ntest\trunning mix\t")
end

return T
