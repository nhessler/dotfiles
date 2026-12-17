-- The seshi command's verbs, given a multiplexer adapter and the words
-- after "seshi" (bin/seshi passes them through main.lua).
local agents = require("agents")
local jobs = require("jobs")
local mail = require("mail")
local pick = require("pick")
local M = {}

M.usage = [[usage:
  seshi agents                    the agents in every session: ID, harness, state, title
  seshi mail ask WHO 'question'   ask another agent and wait for its answer
  seshi mail note WHO 'text'      leave another agent a note and move on: it's typed
                                  in once that agent is at rest, and takes no reply
  seshi mail read ID              show a message sent to you
  seshi mail reply ID 'answer'    answer a question
  seshi mail show ID              a message and its answer, and whether Nathan viewed it
  seshi mail seen ID              note that Nathan viewed it (the board does this)
  seshi mail board                the mail between agents (for leader i): the filter shown
                                  and read_for, the filters, then the rows;
                                  --at FILTER --step N --from PANE
  seshi pick list                 sessions, most recent first, each with its agents' state
  seshi pick go SESSION           switch the app to SESSION (its ID or name); with
                                  --dir D, make it first, if it isn't there, with a
                                  shell in folder D
  seshi pick here                 the name of the session you're in
  seshi pick back                 switch to the session you were in last
  seshi pick next | prev          switch to the next or previous session
  seshi run NAME [ARG...]         run the project's .seshi/NAME in its pane and wait: until
                                  it ends (exits with its status) or, if it keeps
                                  running, until it's up; --no-wait, --timeout S,
                                  --interrupts N and --dir D go before NAME
  seshi stop NAME                 stop it (Ctrl-C); --interrupts N, --dir D before NAME
  seshi jobs                      the project's jobs (for leader r): name, state, and
                                  the arguments it takes; --dir D
  seshi test [NAME]               run seshi's own tests
  seshi test adapter              run the Rex adapter's, on a throwaway server

pick's switches take --from PANE, the pane you're leaving (yours by default), and
--client ID, the app to switch (the first one by default).

WHO is an agent's ID, its pane label, or its title ('dotfiles*[ll]' matches as in a shell).
mail ask exits 0 with the reply, 2 with the end of the other agent's screen when no reply
came, 1 if refused, 4 if the agent never started on it, 5 if held (busy, waiting on its
person, or a draft in its box), 124 after 9 minutes. Give its Bash call a 10-minute timeout.]]

local function finish(mux, code, text)
  if text then
    if code == 0 or code == mail.NO_REPLY then mux.print(text) else mux.err("seshi: " .. text) end
  end
  mux.stop(code)
end

-- The words of argv from index i on, and the --NAME VALUE options among
-- them whose names are in names.
local function parse(argv, i, names)
  local words, opts = {}, {}
  while i <= #argv do
    local a = argv[i]
    local name = a:match("^%-%-(%w+)$")
    if name and names[name] and argv[i + 1] then
      opts[name] = argv[i + 1]
      i = i + 2
    else
      words[#words + 1] = a
      i = i + 1
    end
  end
  return words, opts
end

-- The --NAME VALUE options and --NAME flags at the front of argv, from
-- index i, up to the first other word; and that word's index.
local function lead(argv, i, names, flags)
  local opts = {}
  while argv[i] do
    local name = argv[i]:match("^%-%-([%w-]+)$")
    if name and flags[name] then
      opts[name], i = true, i + 1
    elseif name and names[name] and argv[i + 1] then
      opts[name], i = argv[i + 1], i + 2
    else
      break
    end
  end
  return opts, i
end

-- seshi run [--no-wait] [--timeout S] [--interrupts N] [--dir D] NAME [ARG...]
-- seshi stop [--interrupts N] [--dir D] NAME
local function run_job(mux, argv, stop)
  local opts, i = lead(argv, 2, { timeout = true, interrupts = true, dir = true },
    stop and {} or { ["no-wait"] = true })
  local name = argv[i]
  if not name or (stop and argv[i + 1]) then return finish(mux, 1, M.usage) end
  local args = {}
  for k = i + 1, #argv do args[#args + 1] = argv[k] end
  jobs.run(mux, { name = name, args = args, stop = stop, wait = not opts["no-wait"],
    timeout = opts.timeout, interrupts = opts.interrupts, dir = opts.dir })
end

-- seshi jobs [--dir D]: a row per job, tab-separated: its name, its state
-- (none, idle, or running and the program), and the arguments it takes.
local function list_jobs(mux, argv)
  local opts, i = lead(argv, 2, { dir = true }, {})
  if argv[i] then return finish(mux, 1, M.usage) end
  local dir = opts.dir
  if not dir then
    local me = mux.caller()
    dir = me and (mux.process({ id = me }).foreground or {}).cwd
  end
  local list, err = jobs.list(mux, dir or "")
  if not list then return finish(mux, 1, err) end
  local rows = {}
  for _, j in ipairs(list) do
    local state = j.state == "running" and ("running " .. j.program) or j.state
    rows[#rows + 1] = j.name .. "\t" .. state .. "\t" .. j.takes
  end
  finish(mux, 0, table.concat(rows, "\n"))
end

-- seshi mail board [--at FILTER] [--step N] [--from PANE]
local function run_board(mux, argv)
  local words, opts = parse(argv, 3, { at = true, step = true, from = true })
  if #words > 0 then return finish(mux, 1, M.usage) end
  local b = mail.board(mux, { at = opts.at, step = tonumber(opts.step) or 0, from = opts.from })
  local lines = { b.key .. "\t" .. b.read_for, b.bar }
  for _, r in ipairs(b.rows) do lines[#lines + 1] = r end
  finish(mux, 0, table.concat(lines, "\n"))
end

-- seshi pick VERB [WORD] [--from PANE] [--client ID] [--dir D]
local function run_pick(mux, argv)
  local words, opts = parse(argv, 2, { from = true, client = true, dir = true })
  local verb = words[1]
  if opts.dir and verb ~= "go" then return finish(mux, 1, M.usage) end
  if verb == "here" and #words == 1 then
    local name = pick.here(mux, opts.from)
    if not name then return finish(mux, 1, "can't tell which session you're in") end
    return finish(mux, 0, name)
  elseif verb == "list" and #words == 1 then
    local rows = {}
    for _, s in ipairs(pick.list(mux)) do rows[#rows + 1] = s.name .. "\t" .. s.status end
    return finish(mux, 0, table.concat(rows, "\n"))
  elseif verb == "go" and #words == 2 then
    return finish(mux, pick.go(mux, words[2], opts))
  elseif verb == "back" and #words == 1 then
    return finish(mux, pick.back(mux, opts))
  elseif (verb == "next" or verb == "prev") and #words == 1 then
    return finish(mux, pick.step(mux, verb == "next" and 1 or -1, opts))
  end
  finish(mux, 1, M.usage)
end

function M.run(mux, argv)
  local cmd, sub = argv[1], argv[2]
  if cmd == "agents" and #argv == 1 then
    return finish(mux, 0, agents.format(agents.list(mux), mux.caller()))
  elseif cmd == "mail" and sub == "ask" and #argv == 4 then
    return mail.ask(mux, argv[3], argv[4], function(code, text) finish(mux, code, text) end)
  elseif cmd == "mail" and sub == "note" and #argv == 4 then
    return finish(mux, mail.note(mux, argv[3], argv[4]))
  elseif cmd == "mail" and sub == "read" and #argv == 3 then
    return finish(mux, mail.read(mux, argv[3]))
  elseif cmd == "mail" and sub == "reply" and #argv == 4 then
    return finish(mux, mail.reply(mux, argv[3], argv[4]))
  elseif cmd == "mail" and sub == "show" and #argv == 3 then
    return finish(mux, mail.show(mux, argv[3]))
  elseif cmd == "mail" and sub == "seen" and #argv == 3 then
    return finish(mux, mail.seen(mux, argv[3]))
  elseif cmd == "mail" and sub == "board" then
    return run_board(mux, argv)
  elseif cmd == "pick" then
    return run_pick(mux, argv)
  elseif cmd == "run" or cmd == "stop" then
    return run_job(mux, argv, cmd == "stop")
  elseif cmd == "jobs" then
    return list_jobs(mux, argv)
  end
  finish(mux, 1, M.usage)
end

return M
