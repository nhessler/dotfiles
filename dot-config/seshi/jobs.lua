-- seshi jobs: a project's .seshi/ scripts, each run in the pane labeled
-- with its name. Agents and leader r's picker (seshi/jobs-pick) both come
-- through the seshi command:
--
--   seshi run [--no-wait] [--timeout S] [--interrupts N] [--dir D] NAME [ARG...]
--   seshi stop [--interrupts N] [--dir D] NAME
--   seshi jobs [--dir D]
--
-- Any executable script in the project root's .seshi/ is a job, named for
-- its file (kept out of git by the global excludes), except two names:
-- layout is the layout file (leader =; layout.lua's arrange), and shell is
-- what Rex calls an unnamed pane. Agents never create or change one without
-- asking Nathan: this only runs what's there, so a permission rule for
-- `seshi run` lets an agent run those and nothing else. ARGs are passed to
-- the script quoted, as plain arguments; a script that takes some says so
-- in a line like `# seshi: args=[N]` (leader r asks).
--
-- The project is the nearest folder above --dir (or the calling pane's
-- folder) with the script. The job runs in the caller's session, in its
-- pane labeled NAME, opened at the project root (at the end of the layout's
-- stack) if there's none. If that pane is busy, what's running is stopped
-- first: Ctrl-C, then the shell's prompt. Erlang's VM (Phoenix's mix
-- phx.server, iex) opens its break menu on the first Ctrl-C and ends on a
-- second, so a pane running beam gets two; --interrupts 2 forces two for
-- anything else. Nothing is killed harder than that.
--
-- A job is waited on until it finishes, unless it keeps running (a server,
-- a review TUI, a watcher) and its script says when it's up, in a line like
-- `# seshi: ready=port` (a program in its pane listens on a port), `# seshi:
-- ready=port:4000`, `# seshi: ready=text:Running` (new text in the pane), or
-- `# seshi: ready=start` (up once the shell reports it started, for a job
-- with nothing else to wait for); then it's left running once it's up.
-- --no-wait returns once the job is typed (leader r). --timeout limits the
-- wait (300 seconds for a job with ready, none otherwise).
--
-- Exits with the job's status, or 0 when it's up or stopped; 1 when the
-- script is missing, a stop didn't take, or it exited before it was up;
-- 124 on timeout (the job keeps running); 125 when the shell never reports
-- the start; 126 when it finished but its status was lost.
--
-- How it knows: Rex reads fish's own command marks (OSC 133, which tuios's
-- `run` uses) but doesn't pass them on to scripts yet. So this leaves the
-- pane a file under ~/.local/state/seshi/run/ with the run's number and the
-- line it types; the fish hook (fish/conf.d/seshi-run.fish) sees it when
-- that line runs and reports its start and end as the pane's program
-- status, record seshi-run.

-- This file was once run straight with `rex do`; say what replaced that
-- rather than load as a script and do nothing.
if ... ~= "jobs" then
  error("jobs.lua is part of seshi now: run a job with `seshi run NAME [ARG...]`, "
    .. "stop one with `seshi stop NAME`", 0)
end

local M = {}

M.defaults = {
  ready_timeout = 300,  -- seconds a job with a ready line gets to be up
  start_within  = 5,    -- seconds for its shell to report the start
  stop_within   = 30,   -- seconds for Ctrl-C to bring back the prompt
  open_within   = 15,   -- seconds for a new pane's shell to start
  poll          = 0.2,  -- how often to look for a prompt
  ready_every   = 0.5,  -- how often to look for the sign it's up
}

-- Names a job can't have, and why.
M.RESERVED = {
  layout = "layout can't be a job: .seshi/layout is the layout file (leader =)",
  shell  = "shell can't be a job: it's Rex's label for an unnamed pane",
}

local shells = { fish = true, bash = true, zsh = true, sh = true }

-- At its prompt: the foreground process is the pane's own shell, not
-- something started from it. A script counts as started from it even when
-- it runs as fish, so look at the ancestors too.
local function at_prompt(mux, p)
  local pr = mux.process(p)
  if not (pr.foreground and shells[pr.foreground.name]) then return false end
  for _, a in ipairs(pr.ancestors or {}) do
    if shells[a.name] then return false end
  end
  return true
end
local function foreground(mux, p) return mux.process(p).foreground or {} end

-- fish quoting: single quotes, with \ and ' escaped.
local function q(s) return "'" .. tostring(s):gsub("\\", "\\\\"):gsub("'", "\\'") .. "'" end

-- A script's `# seshi: KEY=VALUE` line's value, the first if several.
local function header(text, key)
  for line in text:gmatch("[^\n]+") do
    local v = line:match("^#%s*seshi:%s*" .. key .. "=(%S.*)$")
    if v then return v end
  end
end

local function up_from(dir) local up = dir:match("^(.*)/[^/]*$"); if up ~= "" then return up end end

-- The caller's session's pane labeled name; nil and why if there are two.
local function job_pane(mux, name)
  local pane
  for _, p in ipairs(mux.panes(nil)) do
    if p.label == name then
      if pane then return nil, "more than one pane is labeled " .. name end
      pane = p
    end
  end
  return pane
end

-- Run (or with o.stop, stop) a job. o: name, args (a list), stop, wait
-- (false to return once typed), timeout, interrupts, dir. It prints and
-- exits through mux, as described above.
function M.run(mux, o)
  local D = M.defaults
  local name = o.name
  local function refuse(why) mux.err("seshi: " .. why); mux.stop(1) end
  if not (type(name) == "string" and name:match("^[%w_.-]+$")) then
    return refuse("a job's name is letters, digits and _ . -")
  end
  if M.RESERVED[name] then return refuse(M.RESERVED[name]) end

  -- The project: the nearest folder at or above the start with .seshi/NAME.
  local me = mux.caller()
  local from = o.dir or (me and foreground(mux, { id = me }).cwd)
  if not from then return refuse("no folder to start from: pass --dir FOLDER") end
  local root = from
  while not mux.fs.exists(root .. "/.seshi/" .. name) do
    root = up_from(root)
    if not root then
      return refuse("no .seshi/" .. name .. " in " .. from .. " or above. Agents: ask Nathan "
        .. "before creating one.")
    end
  end
  local script = root .. "/.seshi/" .. name
  if not mux.fs.executable(script) then return refuse(script .. " isn't executable (chmod +x)") end

  -- A job that keeps running says when it's up, in a `# seshi: ready=...` line.
  local ready = header(mux.fs.read(script) or "", "ready")
  local want_port = ready and tonumber(ready:match("^port:(%d+)$"))
  local want_text = ready and ready:match("^text:(.+)$")
  if ready and not (ready == "start" or ready == "port" or want_port or want_text) then
    return refuse(script .. ": ready must be start, port, port:N or text:TEXT")
  end
  local wait = o.wait ~= false and not o.stop

  -- The line to type: the script, quoted arguments, and a cd if the pane
  -- isn't at the project root.
  local function job_line(cwd)
    local line = ".seshi/" .. name
    for _, w in ipairs(o.args or {}) do line = line .. " " .. q(w) end
    if cwd ~= root then line = "cd " .. q(root) .. "; and " .. line end
    return line
  end

  local handoff
  local function finish(code, why)
    if why then mux.err("seshi: " .. why) end
    if handoff then mux.fs.remove(handoff) end
    mux.stop(code)
  end
  -- A timer's or handler's error ends the run, and takes the handoff along.
  mux.on_error = function(e) finish(1, e) end

  local function run_record(p)
    for _, rec in ipairs(mux.status(p)) do
      if rec.id == "seshi-run" then return rec end
    end
  end

  -- The job being waited on, once start() has typed it: its pane, the run's
  -- number, and how far it's got. The handlers below look here; a script
  -- can only add handlers while it loads, before start() can run.
  local job

  -- Text already on the screen from an earlier run doesn't count.
  local function count_text(p)
    local s, n, i = mux.screen(p, false), 0, 1
    while true do
      local _, e = s:find(want_text, i, true)
      if not e then return n end
      n, i = n + 1, e + 1
    end
  end

  local function check_ready()
    if not job or job.up then return end
    if ready == "start" then
      job.up = job.started
    elseif want_text then
      job.up = count_text(job.pane) > job.text_before
    else
      for _, p in ipairs(mux.ports(job.pane)) do
        if not want_port or p.port == want_port then job.up = true end
      end
    end
    if job.up then
      mux.print(name .. " is up")
      finish(0)
    end
  end

  if wait then
    -- The event only says the pane's status changed, so read its records.
    -- The finished record goes when the next prompt draws, so read it right
    -- away; if it's already gone, say so rather than wait for nothing.
    mux.on("status", function(ev)
      if not job or ev.pane ~= job.pane.id then return end
      local r = run_record(job.pane)
      local msg = tostring(r and r.msg or "")
      if r and (r.state == "working" or msg:find("^run " .. job.run .. " started")) then
        job.started = true
        if ready == "start" then return check_ready() end
      end
      local n, code = msg:match("^run (%d+) exited (%d+)$")
      if r and r.state == "idle" and n == job.run then
        code = tonumber(code)
        if ready then
          finish(code ~= 0 and code or 1, name .. " exited with status " .. code .. " before it was up")
        else
          mux.print(name .. " exited " .. code)
          finish(code)
        end
      elseif not r and job.started and not ready then
        finish(126, name .. " finished, but its exit status was dropped before it was read")
      end
    end)
    if ready == "port" or want_port then
      mux.on("ports", function(ev)
        if job and ev.pane == job.pane.id then check_ready() end
      end)
    end
  end

  -- Type the job into the pane and wait for it to finish, or to be up.
  local function start(p)
    local fg = foreground(mux, p)
    if not at_prompt(mux, p) then
      return finish(1, "the " .. name .. " pane isn't at a shell prompt (it's running " .. tostring(fg.name) .. ")")
    end
    local line = job_line(fg.cwd)

    -- The run's number ties the finish to this job. A pane's last finish
    -- can linger, so never reuse its number.
    local last = run_record(p)
    local previous = last and tostring(last.msg or ""):match("^run (%d+) ")
    local n = 999 + mux.random(9000)
    if tostring(n) == previous then n = (n == 9999) and 1000 or n + 1 end
    job = { pane = p, run = tostring(n), started = false, up = false,
            text_before = want_text and count_text(p) or 0 }

    if wait then
      if ready then mux.every(D.ready_every, check_ready) end  -- text has no event; for ports, a fallback
      local timeout = tonumber(o.timeout) or (ready and D.ready_timeout)
      if timeout then
        mux.after(timeout, function()
          finish(124, "timed out after " .. timeout .. "s; " .. name .. " is still running")
        end)
      end
      mux.after(D.start_within, function()
        if not job.started and not job.up then
          finish(125, "the " .. name .. " pane's shell didn't report the start: is it fish, "
            .. "opened after fish/conf.d/seshi-run.fish was in place? (`exec fish` in it loads it)")
        end
      end)
    end

    -- The handoff: the run's number (and "server" for any job with a ready
    -- line, so the hook doesn't show one that keeps running as working all
    -- day), then the line.
    local dir = mux.state_dir() .. "/run"
    mux.fs.mkdir(dir)
    handoff = dir .. "/" .. (p.id:gsub("^block:", ""))
    mux.fs.write(handoff, job.run .. (ready and " server" or "") .. "\n" .. line)

    -- As a bracketed paste, so fish doesn't expand abbreviations in it,
    -- then Enter.
    local ok, err = mux.write(p, "\27[200~" .. line .. "\27[201~\r")
    if not ok then return finish(1, err) end
    if o.wait == false then
      handoff = nil  -- the hook still needs it
      mux.print(name .. " started")
      mux.stop(0)
    end
  end

  -- Check every poll seconds until check() holds, then call next; give up
  -- with why after limit seconds. The timer is cancelled only after next
  -- has run: a script whose last timer is cancelled ends at its next call
  -- into Rex, even in the middle of that timer's own function.
  local function poll(check, next, limit, why)
    local waited, done, timer = 0, false, nil
    timer = mux.every(D.poll, function()
      if done then return end
      waited = waited + D.poll
      if check() then
        done = true
        next()
        timer:cancel()
      elseif waited >= limit then
        done = true
        finish(1, why)
      end
    end)
  end

  -- Interrupt what's running in the pane, wait for the prompt, then call
  -- next (or end).
  local function stop_then(p, next)
    if at_prompt(mux, p) then
      if next then return next(p) end
      mux.print("nothing was running in the " .. name .. " pane")
      return finish(0)
    end
    local fg = foreground(mux, p).name or ""
    local times = tonumber(o.interrupts) or (fg:find("^beam") and 2 or 1)
    mux.write(p, "\3")
    if times > 1 then mux.after(0.5, function() mux.write(p, "\3") end) end
    poll(function() return at_prompt(mux, p) end, function()
      if next then return next(p) end
      mux.print(name .. " stopped")
      finish(0)
    end, D.stop_within, name .. " is still running " .. D.stop_within .. "s after Ctrl-C (" .. fg
      .. "); try --interrupts 2, or stop it by hand")
  end

  local pane, err = job_pane(mux, name)
  if err then return refuse(err) end
  if pane then
    stop_then(pane, (not o.stop) and start or nil)
  elseif o.stop then
    mux.print("there's no " .. name .. " pane")
    mux.stop(0)
  else
    -- Beside the first tiled pane of the active window; the layout puts it
    -- at the end of the stack.
    local ws, anchor = mux.windows(nil), nil
    for _, w in ipairs(ws.list) do
      if w.id == ws.active and w.tiled[1] then anchor = w.tiled[1].id end
    end
    local id, why = mux.split(nil, anchor, { label = name, cwd = root, focus = false })
    if not id then return refuse(why) end
    local new = { id = id }
    poll(function() return at_prompt(mux, new) end, function() start(new) end,
      D.open_within, "the new " .. name .. " pane's shell didn't start")
  end
end

-- The jobs of the project from dir up (the nearest folder with a .seshi/),
-- for leader r's picker: { name, takes, state, program } each, in name
-- order, where takes is its args line ("" if none) and state is "none" (no
-- pane yet), "idle" (at its prompt) or "running" (program, in its pane).
-- Nil and why when there's no .seshi/ or nothing in it can run.
function M.list(mux, dir)
  local root = dir
  while root and not mux.fs.exists(root .. "/.seshi") do root = up_from(root) end
  if not root then return nil, "no .seshi/ folder in " .. tostring(dir) .. " or above, so no jobs to run" end
  local panes = {}
  for _, p in ipairs(mux.panes(nil)) do panes[p.label] = panes[p.label] or p end
  local out = {}
  for _, file in ipairs(mux.fs.list(root .. "/.seshi")) do
    local path = root .. "/.seshi/" .. file
    if not M.RESERVED[file] and mux.fs.executable(path) then
      local p = panes[file]
      local row = { name = file, takes = header(mux.fs.read(path) or "", "args") or "" }
      if not p then
        row.state = "none"
      elseif at_prompt(mux, p) then
        row.state = "idle"
      else
        row.state, row.program = "running", foreground(mux, p).name or ""
      end
      out[#out + 1] = row
    end
  end
  if #out == 0 then return nil, "no executable scripts in " .. root .. "/.seshi/" end
  return out
end

return M
