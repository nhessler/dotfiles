local cli = require("cli")
local fake = require("fake")
local T = {}

function T.agents_prints_the_table(t)
  local f = fake.new()
  f.add_session("s1", "dotfiles")
  f.add_pane{ id = "block:a-111111", session = "s1", app = "claude-code", state = "idle", title = "x" }
  cli.run(f, { "agents" })
  t.eq(f.stopped, 0)
  t.has(f.out[1], "111111  claude")
end

function T.unknown_words_print_usage(t)
  local f = fake.new()
  cli.run(f, { "mail", "send" })
  t.eq(f.stopped, 1)
  t.has(f.errs[1], "usage:")
end

function T.read_errors_go_to_stderr(t)
  local f = fake.new()
  f.me = "block:a-111111"
  cli.run(f, { "mail", "read", "0001" })
  t.eq(f.stopped, 1)
  t.has(f.errs[1], "there's no mail 0001")
end

return T
