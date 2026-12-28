-- Shows a pane in the app labelled args.app, through the server that has the pane.
local a = rex.args
rex.call("session.attach_all", { event_scope = "session" })
local _, err = rex.call("session.focus_block", { session_id = a.session, block_id = a.block })
if err ~= nil then error("that pane is gone: " .. tostring(err), 0) end
if a.app == "" then return end
local client, at
for _, c in ipairs(rex.call("client.list").clients or {}) do
  local info = c.info or {}
  if info.kind == "app" and info.label == a.app and c.connection_state == "connected"
     and (not at or (c.connected_at or "") > at) then
    client, at = c.client_id, c.connected_at or ""
  end
end
if not client then error("this app isn't connected to that machine", 0) end
_, err = rex.call("client.perform", { client_id = client, action = "session.select",
  args = { session_id = a.session, window_id = a.window ~= "" and a.window or nil } })
if err ~= nil then error(tostring(err), 0) end
