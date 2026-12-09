-- Long-running helpers for Rex (rex do watch.lua --all). Event handlers only
-- run in a script like this, never in init.lua, so init.lua starts this each
-- time the server loads the config; see the end of init.lua.

-- Scratch hides when it loses focus: after a layout change, minimize any
-- visible floating scratch pane that isn't its window's focused block. The
-- check waits a moment so a burst of changes (making scratch and focusing it)
-- is looked at once, when it has settled.
local function hide_unfocused_scratch(session_id)
  local view = rex.session.view{ session_id = session_id }
  for _, w in ipairs(view and view.windows or {}) do
    for _, layer in ipairs(w.layers or {}) do
      if layer.kind == "floating" and layer.state ~= "minimized" then
        for _, b in ipairs(layer.blocks or {}) do
          if b.label == "scratch" and b.block_id ~= w.focused_block_id then
            rex.session.set_layer_state{
              session_id = session_id, layer_id = layer.layer_id, state = "minimized",
            }
          end
        end
      end
    end
  end
end

local pending = {}
rex.on("session_view_changed", function(ctx)
  local sid = ctx.session_id
  if pending[sid] then pending[sid]:cancel() end
  pending[sid] = rex.after(0.15, function()
    pending[sid] = nil
    hide_unfocused_scratch(sid)
  end)
end)
