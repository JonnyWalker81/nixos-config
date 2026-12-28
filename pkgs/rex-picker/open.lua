-- Opens the picker over the session that asked, or, when another machine has that
-- session, over a session of this one.
local a = rex.args
rex.call("session.attach_all", { event_scope = "session" })
local here, first
for _, s in ipairs(rex.call("session.list").sessions or {}) do
  first = first or s.session_id
  if s.session_id == a.session then here = s.session_id end
  for _, b in ipairs((rex.session.list_blocks{ session_id = s.session_id } or {}).blocks or {}) do
    if b.label == "rex-picker" then rex.call("block.close", { session_id = s.session_id, block_id = b.block_id }) end
  end
end
local target = here or first
if not target then error("no session on this machine to open the picker in", 0) end
local app
for _, c in ipairs(rex.call("client.list").clients or {}) do
  if c.client_id == a.client then app = c.info and c.info.label end
end
local command = { a.bin, "ui", app or "", a.server, a.session, a.block }
local layout = rex.layout.block{ flavor = "com.superlogical.terminal.shell", options = { command = command, shell = "none" } }
layout.block.label = "rex-picker"
local made, err = rex.session.new_layer{ session_id = target, bounds = { 0.08, 0.08, 0.84, 0.84 }, focus = true, layout = layout }
if not made then error(tostring(err), 0) end
if not here then
  local _, e = rex.call("client.perform", { client_id = a.client, action = "session.select", args = { session_id = target } })
  if e ~= nil then error(tostring(e), 0) end
end
