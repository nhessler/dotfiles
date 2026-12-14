-- The seshi command's Lua side: bin/seshi runs it with rex do, passing the
-- folder it lives in (root) and the command's words (argv).
local args = rex.args or {}
package.path = args.root .. "/?.lua;" .. package.path
local mux = require("adapters.rex").new(rex)
require("cli").run(mux, args.argv or {})
