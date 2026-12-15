-- seshi test [NAME]: run seshi's unit tests in Rex's own Lua (5.1). Each
-- test/NAME_test.lua returns a table of test functions, each called with
-- t, the checks. Tests use test/fake.lua for the multiplexer; the real rex
-- is swapped for a stub that errors, so no test can touch the server.
local real = rex
local args = real.args or {}
local root = args.root
package.path = root .. "/?.lua;" .. root .. "/test/?.lua;" .. package.path
rex = setmetatable({}, { __index = function(_, k)
  error("a test touched rex." .. tostring(k) .. "; tests use the fake multiplexer", 2)
end })

local SUITES = { "screen", "harness", "agents", "mailbox", "mail", "pick", "cli" }

local function show(v)
  if type(v) == "string" then return string.format("%q", v) end
  return tostring(v)
end

local t = {}
function t.eq(got, want, what)
  if got ~= want then error((what and what .. ": " or "") .. "got " .. show(got) .. ", want " .. show(want), 2) end
end
function t.ok(v, what) if not v then error((what or "expected true") .. ", got " .. show(v), 2) end end
function t.has(s, part, what)
  if type(s) ~= "string" or not s:find(part, 1, true) then
    error((what and what .. ": " or "") .. show(s) .. " doesn't contain " .. show(part), 2)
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
local only = (args.argv or {})[1]
local passed, failures = 0, {}
for _, suite in ipairs(SUITES) do
  if not only or only == suite then
    local tests = require(suite .. "_test")
    local names = {}
    for name in pairs(tests) do names[#names + 1] = name end
    table.sort(names)
    for _, name in ipairs(names) do
      local ok, err = pcall(tests[name], t)
      if ok then passed = passed + 1
      else failures[#failures + 1] = "FAIL " .. suite .. ": " .. name .. "\n     " .. tostring(err) end
      io.write(ok and paint(32, ".") or paint(31, "F"))
      io.flush()
    end
  end
end
io.write("\n")
for _, f in ipairs(failures) do print(f) end
print(passed .. " passed, " .. #failures .. " failed")
real.stop(#failures > 0 and 1 or 0)
