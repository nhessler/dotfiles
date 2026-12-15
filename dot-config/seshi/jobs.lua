-- seshi jobs: run one of a project's .seshi/ scripts in the pane labeled
-- with its name, and wait for it. Leader r's picker (seshi/jobs-pick) and
-- agents both come through here.
--
--   rex do ~/.config/seshi/jobs.lua name=JOB [args='more words']
--   rex do ~/.config/seshi/jobs.lua name=JOB stop=true
--
-- Any executable script in the project root's .seshi/ is a job, named for
-- its file (kept out of git by the global excludes), except two names:
-- layout is the layout file (leader =; layout.lua's arrange), and shell is
-- what Rex calls an unnamed pane. Agents never create or change one without
-- asking Nathan: this only runs what's there, so a permission rule for
-- jobs.lua lets an agent run those and nothing else. args are passed to the
-- script quoted, as plain arguments; a script that takes some says so in a
-- line like `# seshi: args=[N]` (leader r asks).
--
-- The project is the nearest folder above dir= (or the calling pane's
-- folder) with the script. The job runs in the session's pane labeled NAME,
-- opened at the project root (at the end of the layout's stack) if there's
-- none. If that pane is busy, what's running is stopped first: Ctrl-C, then
-- the shell's prompt. Erlang's VM (Phoenix's mix phx.server, iex) opens its
-- break menu on the first Ctrl-C and ends on a second, so a pane running
-- beam gets two; interrupts=2 forces two for anything else. Nothing is
-- killed harder than that.
--
-- A job is waited on until it finishes, unless it keeps running (a server,
-- a review TUI, a watcher) and its script says when it's up, in a line like
-- `# seshi: ready=port` (a program in its pane listens on a port), `# seshi:
-- ready=port:4000`, `# seshi: ready=text:Running` (new text in the pane), or
-- `# seshi: ready=start` (up once the shell reports it started, for a job
-- with nothing else to wait for); then it's left running once it's up.
-- wait=false returns once the job is typed (leader r). timeout=SECONDS
-- limits the wait (300 for a job with ready, none otherwise).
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
-- that line runs and reports its start and end to Rex.
local term = "com.superlogical.terminal"
local shells = { fish = true, bash = true, zsh = true, sh = true }
local args = rex.args or {}
local name = args.name
if not (type(name) == "string" and name:match("^[%w_.-]+$")) then
  error("usage: jobs.lua name=JOB [args=WORDS] [restart is automatic | stop=true] "
    .. "[wait=false] [timeout=SECONDS] [interrupts=2] [dir=FOLDER]", 0)
end
if name == "layout" or name == "shell" then
  error(name .. " can't be a job: " .. (name == "layout"
    and ".seshi/layout is the layout file (leader =)" or "shell is Rex's label for an unnamed pane"), 0)
end

local function call(block_id, method, a)
  a = a or {}
  a.block_id = block_id
  return rex.block.call(term, method, a)
end
local function foreground(block_id)
  local p = call(block_id, "process")
  return p and p.foreground or {}
end
-- At its prompt: the foreground process is the pane's own shell, not
-- something started from it. A script counts as started from it even when
-- it runs as fish, so look at the ancestors too.
local function at_prompt(block_id)
  local p = call(block_id, "process")
  if not (p and p.foreground and shells[p.foreground.name]) then return false end
  for _, a in ipairs(p.ancestors or {}) do
    if shells[a.name] then return false end
  end
  return true
end
local function exists(path) return (rex.exec{ "test", "-e", path } or {}).ok end
local function executable(path) return (rex.exec{ "test", "-x", path } or {}).ok end

-- fish quoting: single quotes, with \ and ' escaped.
local function q(s) return "'" .. tostring(s):gsub("\\", "\\\\"):gsub("'", "\\'") .. "'" end

-- The project: the nearest folder at or above the start with .seshi/NAME.
local from = args.dir or (rex.block_id and foreground(rex.block_id).cwd)
if not from then error("no folder to start from: pass dir=FOLDER", 0) end
local root = from
while not exists(root .. "/.seshi/" .. name) do
  local up = root:match("^(.*)/[^/]*$")
  if not up or up == "" or up == root then
    error("no .seshi/" .. name .. " in " .. from .. " or above. Agents: ask Nathan "
      .. "before creating one.", 0)
  end
  root = up
end
local script = root .. "/.seshi/" .. name
if not executable(script) then error(script .. " isn't executable (chmod +x)", 0) end

-- A job that keeps running says when it's up, in a `# seshi: ready=...` line.
local ready
for line in io.lines(script) do
  ready = ready or line:match("^#%s*seshi:%s*ready=(%S.*)$")
end
local want_port = ready and tonumber(ready:match("^port:(%d+)$"))
local want_text = ready and ready:match("^text:(.+)$")
if ready and not (ready == "start" or ready == "port" or want_port or want_text) then
  error(script .. ": ready must be start, port, port:N or text:TEXT", 0)
end

-- The line to type: the script, quoted arguments, and a cd if the pane
-- isn't at the project root.
-- args=3 on the command line arrives as a number, so take any non-list as
-- text and split it into words.
local words = args.args
if words ~= nil and type(words) ~= "table" then
  local list = {}
  for w in tostring(words):gmatch("%S+") do list[#list + 1] = w end
  words = list
end
local function job_line(cwd)
  local line = ".seshi/" .. name
  for _, w in ipairs(words or {}) do line = line .. " " .. q(w) end
  if cwd ~= root then line = "cd " .. q(root) .. "; and " .. line end
  return line
end

local state = os.getenv("XDG_STATE_HOME") or (os.getenv("HOME") .. "/.local/state")
local handoff
local function finish(code, why)
  if why then io.stderr:write(why .. "\n") end
  if handoff then os.remove(handoff) end
  rex.stop(code)
end

-- Rex keeps a timer's error to itself and the script just ends with 0, so
-- report one and fail.
local function safely(fn, ...)
  local ok, err = pcall(fn, ...)
  if not ok then finish(1, tostring(err)) end
end

local function run_record(block_id)
  local ps = call(block_id, "program_status")
  for _, rec in ipairs(ps and ps.records or {}) do
    if rec.id == "seshi-run" then return rec end
  end
end

-- The job being waited on, once start() has typed it: its pane, the run's
-- number, and how far it's got. The handlers below look here; Rex only
-- lets a script register handlers while it loads, before start() can run.
local job

-- Text already on the screen from an earlier run doesn't count.
local function count_text(pane)
  local f = call(pane, "format")
  local s, n, i = f and f.content or "", 0, 1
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
    local ps = call(job.pane, "ports")
    for _, p in ipairs(ps and ps.ports or {}) do
      if not want_port or p.port == want_port then job.up = true end
    end
  end
  if job.up then
    print(name .. " is up")
    finish(0)
  end
end

if args.wait ~= false and not args.stop then
  -- The event only says the pane's status changed, so read its records.
  -- The finished record goes when the next prompt draws, so read it right
  -- away; if it's already gone, say so rather than wait for nothing.
  rex.on("terminal.program_status_changed", function(ev, ctx)
    if not job or (ctx.block_id or ev.block_id) ~= job.pane then return end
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
        print(name .. " exited " .. code)
        finish(code)
      end
    elseif not r and job.started and not ready then
      finish(126, name .. " finished, but Rex dropped its exit status before it was read")
    end
  end)
  if ready == "port" or want_port then
    rex.on("terminal.ports_changed", function(ev, ctx)
      if job and (ctx.block_id or ev.block_id) == job.pane then check_ready() end
    end)
  end
end

-- Type the job into the pane and wait for it to finish, or to be up.
local function start(pane)
  local fg = foreground(pane)
  if not at_prompt(pane) then
    return finish(1, "the " .. name .. " pane isn't at a shell prompt (it's running " .. tostring(fg.name) .. ")")
  end
  local line = job_line(fg.cwd)

  -- The run's number ties the finish to this job. A pane's last finish can
  -- linger, so never reuse its number (the seed changes once a second).
  local last = run_record(pane)
  local previous = last and tostring(last.msg or ""):match("^run (%d+) ")
  math.randomseed(os.time())
  local run = tostring(math.random(1000, 9999))
  while run == previous do run = tostring(math.random(1000, 9999)) end
  job = { pane = pane, run = run, started = false, up = false,
          text_before = want_text and count_text(pane) or 0 }

  if args.wait ~= false then
    if ready then rex.every(0.5, check_ready) end  -- text has no event; for ports, a fallback
    local timeout = tonumber(args.timeout) or (ready and 300)
    if timeout then
      rex.after(timeout, function()
        finish(124, "timed out after " .. timeout .. "s; " .. name .. " is still running")
      end)
    end
    rex.after(5, function()
      if not job.started and not job.up then
        finish(125, "the " .. name .. " pane's shell didn't report the start: is it fish, "
          .. "opened after fish/conf.d/seshi-run.fish was in place? (`exec fish` in it loads it)")
      end
    end)
  end

  -- The handoff: the run's number (and "server" for any job with a ready
  -- line, so the hook doesn't show one that keeps running as working all
  -- day), then the line.
  rex.exec{ "mkdir", "-p", state .. "/seshi/run" }
  handoff = state .. "/seshi/run/" .. pane:gsub("^block:", "")
  local f = assert(io.open(handoff, "w"))
  f:write(run .. (ready and " server" or "") .. "\n" .. line)
  f:close()

  -- As a bracketed paste, so fish doesn't expand abbreviations in it, then
  -- Enter. (This server's terminals take write, not input.)
  local _, err = call(pane, "write", { data = "\27[200~" .. line .. "\27[201~\r" })
  if err then return finish(1, err) end
  if args.wait == false then
    handoff = nil  -- the hook still needs it
    print(name .. " started")
    rex.stop(0)
  end
end

-- Check every 0.2s until check() holds, then call next; give up with why
-- after limit seconds. The timer is cancelled only after next has run: a
-- script whose last timer is cancelled ends at its next call into Rex, even
-- in the middle of that timer's own function.
local function poll(check, next, limit, why)
  local waited, done, timer = 0, false, nil
  timer = rex.every(0.2, function()
    if done then return end
    waited = waited + 0.2
    if check() then
      done = true
      safely(next)
      timer:cancel()
    elseif waited >= limit then
      done = true
      finish(1, why)
    end
  end)
end

-- Interrupt what's running in the pane, wait for the prompt, then call next
-- (or end).
local function stop_then(pane, next)
  if at_prompt(pane) then
    if next then return next(pane) end
    print("nothing was running in the " .. name .. " pane")
    return finish(0)
  end
  local fg = foreground(pane).name or ""
  local times = tonumber(args.interrupts) or (fg:find("^beam") and 2 or 1)
  call(pane, "write", { data = "\3" })
  if times > 1 then rex.after(0.5, function() call(pane, "write", { data = "\3" }) end) end
  poll(function() return at_prompt(pane) end, function()
    if next then return next(pane) end
    print(name .. " stopped")
    finish(0)
  end, 30, name .. " is still running 30s after Ctrl-C (" .. fg .. "); try interrupts=2, or stop it by hand")
end

-- The job's pane: the session's pane labeled NAME, or a new one.
local pane
for _, b in ipairs((rex.session.list_blocks{} or {}).blocks or {}) do
  if b.label == name then
    if pane then error("more than one pane is labeled " .. name, 0) end
    pane = b.block_id
  end
end

if pane then
  stop_then(pane, (not args.stop) and start or nil)
elseif args.stop then
  print("there's no " .. name .. " pane")
else
  -- Beside a tiled pane of the active window; the layout puts it at the
  -- end of the stack.
  local view = rex.session.view{}
  local anchor
  for _, w in ipairs(view and view.windows or {}) do
    for _, layer in ipairs(w.window_id == view.active_window_id and w.layers or {}) do
      local node = layer.kind == "tiled" and layer.layout
      while node and not node.block_id do node = node.split and node.split.before end
      anchor = anchor or (node and node.block_id)
    end
  end
  local made, err = rex.session.new_split{
    anchor_id = anchor, direction = "horizontal", side = "after", focus = false,
    layout = { block = { flavor = term .. ".shell", label = name, options = { cwd = root } } },
  }
  if err then error(err, 0) end
  local new = made.block_ids[1]
  poll(function() return at_prompt(new) end, function() start(new) end,
    15, "the new " .. name .. " pane's shell didn't start")
end
