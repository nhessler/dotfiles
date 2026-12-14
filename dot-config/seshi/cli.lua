-- The seshi command's verbs, given a multiplexer adapter and the words
-- after "seshi" (bin/seshi passes them through main.lua).
local agents = require("agents")
local mail = require("mail")
local M = {}

M.usage = [[usage:
  seshi agents                    the agents in every session: ID, harness, state, title
  seshi mail ask WHO 'question'   ask another agent and wait for its answer
  seshi mail read ID              show a message sent to you
  seshi mail reply ID 'answer'    answer one
  seshi test [NAME]               run seshi's own tests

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

function M.run(mux, argv)
  local cmd, sub = argv[1], argv[2]
  if cmd == "agents" and #argv == 1 then
    return finish(mux, 0, agents.format(agents.list(mux), mux.caller()))
  elseif cmd == "mail" and sub == "ask" and #argv == 4 then
    return mail.ask(mux, argv[3], argv[4], function(code, text) finish(mux, code, text) end)
  elseif cmd == "mail" and sub == "read" and #argv == 3 then
    return finish(mux, mail.read(mux, argv[3]))
  elseif cmd == "mail" and sub == "reply" and #argv == 4 then
    return finish(mux, mail.reply(mux, argv[3], argv[4]))
  end
  finish(mux, 1, M.usage)
end

return M
