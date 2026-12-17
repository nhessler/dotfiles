-- seshi test [NAME]: run seshi's unit tests in Rex's own Lua (5.1). Each
-- test/NAME_test.lua returns a table of test functions, each called with
-- t, the checks. Tests use test/fake.lua for the multiplexer; the real rex
-- is swapped for a stub that errors, so no test can touch the server.
--
-- The one exception is `seshi test adapter`: the Rex adapter's own tests,
-- which talk to a real server -- only ever the throwaway test/adapter.sh
-- starts, which this checks again before any test runs.
local real = rex
local args = real.args or {}
local root = args.root
package.path = root .. "/?.lua;" .. root .. "/test/?.lua;" .. package.path

local SUITES = { "screen", "harness", "agents", "mailbox", "mail", "pick", "layout", "scratch", "jobs", "cli" }
local only = (args.argv or {})[1]

-- Why the server this runs in isn't test/adapter.sh's throwaway, or nil:
-- it must be the process the script started, by pid and instance ID, and
-- it must have begun with no sessions.
local function not_throwaway()
  local tw = args.throwaway
  if not tw then return "they run through test/adapter.sh (seshi test adapter), which starts a throwaway server" end
  local ok, st = pcall(real.call, "server.status", {})
  if not ok or not st then return "can't ask the server who it is: " .. tostring(st) end
  if st.pid ~= tw.pid or st.instance_id ~= tw.instance then
    return "this server is pid " .. tostring(st.pid) .. ", not the throwaway (pid " .. tostring(tw.pid) .. ")"
  end
  local list = real.call("session.list", {}) or {}
  if #(list.sessions or {}) > 0 then return "this server already has sessions; the throwaway starts with none" end
end

if only == "adapter" then
  local why = not_throwaway()
  if why then
    io.stderr:write("seshi: refusing the adapter tests: " .. why .. "\n")
    real.stop(1)
    return
  end
  SUITES = { "adapter" }
else
  rex = setmetatable({}, { __index = function(_, k)
    error("a test touched rex." .. tostring(k) .. "; tests use the fake multiplexer", 2)
  end })
end

local function show(v)
  if type(v) == "string" then return string.format("%q", v) end
  return tostring(v)
end

-- The checks. A failed one raises its message alone: where it failed is
-- found from the stack (below), since Rex's error() puts a level's
-- position one frame off.
local t = {}
function t.eq(got, want, what)
  if got ~= want then error((what and what .. ": " or "") .. "got " .. show(got) .. ", want " .. show(want), 0) end
end
function t.ok(v, what) if not v then error((what or "expected true") .. ", got " .. show(v), 0) end end
function t.has(s, part, what)
  if type(s) ~= "string" or not s:find(part, 1, true) then
    error((what and what .. ": " or "") .. show(s) .. " doesn't contain " .. show(part), 0)
  end
end
function t.fixture(name)
  local f = assert(io.open(root .. "/test/fixtures/" .. name, "r"))
  local s = f:read("*a")
  f:close()
  return s
end

-- A dot for each test that passes and an F for each that fails, as they
-- run, green and red on a terminal; then what failed, and the count.
local function paint(code, s)
  if not args.color then return s end
  return "\27[" .. code .. "m" .. s .. "\27[0m"
end
-- A failure's test lines: each test file's line on the stack when it
-- failed, innermost first (a helper's, then the test's), as paths from
-- where seshi test was run. error() reports any level's position, so this
-- needs no debug library.
local function from_cwd(path)
  local cwd = args.cwd
  if cwd and path:sub(1, #cwd + 1) == cwd .. "/" then return path:sub(#cwd + 2) end
  return path
end
local function test_lines()
  local out, seen = {}, {}
  for level = 2, 50 do
    local _, where = pcall(error, "", level)
    local at = type(where) == "string" and where:match("([%w_]+_test%.lua:%d+):")
    if at and not seen[at] then
      seen[at] = true
      out[#out + 1] = from_cwd(root .. "/test/" .. at)
    end
  end
  return out
end
-- xpcall's handler, run where the test failed: the message (a component's
-- path in it shortened the same way), then its lines.
local function caught(err)
  local msg = tostring(err)
  if args.cwd then msg = msg:gsub((args.cwd .. "/"):gsub("%p", "%%%0"), "") end
  local lines = { msg }
  for _, at in ipairs(test_lines()) do lines[#lines + 1] = "at " .. at end
  return table.concat(lines, "\n     ")
end

t.args = args

-- Run a table of tests, in name order. A suite's tests run at once; its
-- "later" table, if it has one, runs after a second's pause,
-- for what only happens once this script gives Rex back its loop, such as
-- event handlers being called.
local passed, failures, later = 0, {}, {}
local function run(suite, tests)
  local names = {}
  for name, fn in pairs(tests) do
    if type(fn) == "function" then names[#names + 1] = name end
  end
  table.sort(names)
  for _, name in ipairs(names) do
    local ok, err = xpcall(function() tests[name](t) end, caught)
    if ok then passed = passed + 1
    else failures[#failures + 1] = "FAIL " .. suite .. ": " .. name .. "\n     " .. err end
    io.write(ok and paint(32, ".") or paint(31, "F"))
    io.flush()
  end
end
local function finish()
  io.write("\n")
  for _, f in ipairs(failures) do print(f) end
  print(passed .. " passed, " .. #failures .. " failed")
  real.stop(#failures > 0 and 1 or 0)
end

for _, suite in ipairs(SUITES) do
  if not only or only == suite then
    local tests = require(suite .. "_test")
    run(suite, tests)
    if tests.later then later[#later + 1] = { suite = suite, tests = tests.later } end
  end
end
if #later == 0 then
  finish()
else
  real.after(1, function()
    for _, l in ipairs(later) do run(l.suite, l.tests) end
    finish()
  end)
end
