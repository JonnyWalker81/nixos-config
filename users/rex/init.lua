-- Rex configuration.
--
-- DWM-style keyboard-centric workflow, modeled after
-- JonnyWalker81/dwm (xmonad-parity branch) config.h.
--
-- Concept mapping from DWM to Rex:
--   DWM tag/workspace  -> Rex session   (alt+1..9 jumps to session N)
--   DWM window         -> Rex pane      (block within a tab)
--                         Rex tab       (cmd+1..9 within a session, alt+n/p to cycle)
--   DWM monitor        -> n/a (use Rex sessions for project contexts)
--   DWM MODKEY (Alt)   -> Alt (Option on macOS)
--
-- Reload after editing with: rex config reload
-- Inspect bindings with:     rex keymap

-- =========================================================================
-- Vim-style pane navigation (kept from previous config as a fallback)
-- =========================================================================
rex.bind("ctrl+h", "pane.focus", { direction = "left" })
rex.bind("ctrl+j", "pane.focus", { direction = "down" })
rex.bind("ctrl+k", "pane.focus", { direction = "up" })
rex.bind("ctrl+l", "pane.focus", { direction = "right" })

-- =========================================================================
-- Sessions = DWM tags/workspaces (alt+1..9 jumps to session N)
-- =========================================================================
-- Aggregates sessions across the local server AND every registered remote
-- host, so the index matches what you see in the Rex sidebar. Hosts are
-- queried via `rex -S <host>`; unreachable ones are skipped silently.
-- Results are cached for a few seconds so repeated keypresses don't reshell.
local session_cache = { list = nil, time = 0 }
local SESSION_CACHE_TTL = 3    -- seconds; short so Rex.app reconnects don't strand us
local HOST_QUERY_TIMEOUT = 2   -- seconds per host

-- rex.exec inherits a minimal PATH when spawned by Rex.app's bundled
-- server (or NixOS's systemd user units), so the `rex` CLI isn't found
-- by name. Locate it at load time; pass an explicit PATH so `rex`
-- itself finds ssh, etc. Candidates cover macOS and NixOS/Linux layouts.
local function discover_rex_bin()
  local home = os.getenv("HOME") or ""
  local candidates = {
    home .. "/.local/bin/rex",
    home .. "/.nix-profile/bin/rex",
    "/run/current-system/sw/bin/rex",
    "/etc/profiles/per-user/cipher/bin/rex",
    "/opt/homebrew/bin/rex",
    "/usr/local/bin/rex",
    "/usr/bin/rex",
    "/Users/phantom/Library/Application Support/com.superlogical.rex/RexServer/Versions/Current/Rex Server.app/Contents/MacOS/rex",
  }
  for _, p in ipairs(candidates) do
    if p and p ~= "" then
      local f = io.open(p, "rb")
      if f then f:close(); return p end
    end
  end
  return "rex"
end
local REX_BIN = discover_rex_bin()
local EXEC_ENV = {
  PATH = table.concat({
    (os.getenv("HOME") or "") .. "/.nix-profile/bin",
    "/run/current-system/sw/bin",
    "/opt/homebrew/bin",
    "/usr/local/bin",
    "/usr/bin",
    "/bin",
    "/usr/sbin",
    "/sbin",
  }, ":"),
}

-- List remote-server endpoints reachable from Lua. Returns a list of
-- URLs we can hand to `rex -S`. Two sources, in order:
--   1. Live SSH tunnels Rex.app maintains at ~/Library/Application Support/rex/ssh/
--      as hex-named .sock files (used for ssh:// hosts). Local unix sockets,
--      fastest, no auth.
--   2. Entries in `hosts.list` whose endpoint is NOT ssh:// (Tailscale
--      direct, https://, tailnet://). These are reached by the hostname.
local function list_remote_endpoints()
  local endpoints = {}
  local seen = {}

  local ssh_dir = (os.getenv("HOME") or "") .. "/Library/Application Support/rex/ssh"
  local listing = rex.exec({ "ls", ssh_dir }, { env = EXEC_ENV })
  if listing and listing.ok and listing.stdout then
    local names = {}
    for name in listing.stdout:gmatch("[^\n]+") do
      if name:match("^%x+%.sock$") then table.insert(names, name) end
    end
    table.sort(names) -- stable order across keypresses
    for _, name in ipairs(names) do
      local url = "unix://" .. (ssh_dir .. "/" .. name):gsub(" ", "%%20")
      if not seen[url] then seen[url] = true; table.insert(endpoints, url) end
    end
  end

  local hosts = rex.call("hosts.list")
  if hosts and hosts.hosts then
    for _, h in ipairs(hosts.hosts) do
      for _, ep in ipairs(h.endpoints or {}) do
        if ep and ep ~= "" and not ep:match("^ssh://") and not seen[ep] then
          seen[ep] = true
          table.insert(endpoints, ep)
        end
      end
    end
  end

  return endpoints
end

-- Derive this device's Mac-app label from the invoking client (ctx.client_id).
-- Why ctx and not client.list: remote servers often have *several* clients
-- labeled "Jonathan's MacBook Pro" — old disconnected reconnections that
-- Rex still reports as "connected". Using ctx picks the exact app that
-- fired the key, never a stale neighbor.
local function want_label(ctx)
  if ctx and ctx.client_id then
    local r = rex.call("client.inspect", { client_id = ctx.client_id })
    if r and r.client and r.client.info then
      local lbl = r.client.info.label
      if lbl and lbl ~= "" then return lbl end
    end
  end
  -- Fallback for `rex do` script context where ctx is the CLI.
  local cres = rex.call("client.list")
  if cres and cres.clients then
    local best, best_at
    for _, c in ipairs(cres.clients) do
      local info = c.info or {}
      if info.kind == "app" and info.name == "Rex"
         and c.connection_state == "connected" then
        if not best_at or (c.connected_at or "") > best_at then
          best = info.label; best_at = c.connected_at or ""
        end
      end
    end
    return best
  end
  return nil
end

-- Resolve the Mac-app client on a given server URL whose label matches
-- `want` (the local device's label). Falls back to most-recently-connected
-- Rex app if no label match is found.
local function mac_client_on(server_url, want)
  local r = rex.exec(
    { REX_BIN, "-S", server_url, "client", "ls", "--json" },
    { timeout = HOST_QUERY_TIMEOUT, env = EXEC_ENV }
  )
  if not r or not r.ok or not r.stdout or r.stdout == "" then return nil end
  local data = rex.json.decode(r.stdout)
  if not data or not data.clients then return nil end

  local best, best_at
  for _, c in ipairs(data.clients) do
    local info = c.info or {}
    if info.kind == "app" and info.name == "Rex"
       and c.connection_state == "connected" then
      if want and info.label == want then return c.client_id end
      if not best_at or (c.connected_at or "") > best_at then
        best = c.client_id
        best_at = c.connected_at or ""
      end
    end
  end
  return best
end

local function all_sessions()
  local now = os.time()
  if session_cache.list and (now - session_cache.time) < SESSION_CACHE_TTL then
    return session_cache.list
  end

  local result = {}
  local seen_ids = {}

  local local_list = rex.call("session.list")
  if local_list and local_list.sessions then
    for _, s in ipairs(local_list.sessions) do
      if not seen_ids[s.session_id] then
        seen_ids[s.session_id] = true
        table.insert(result, { session_id = s.session_id, label = s.label, host = nil })
      end
    end
  end

  for _, endpoint in ipairs(list_remote_endpoints()) do
    local sres = rex.exec(
      { REX_BIN, "-S", endpoint, "api", "call", "session.list" },
      { timeout = HOST_QUERY_TIMEOUT, env = EXEC_ENV }
    )
    if sres and sres.ok and sres.stdout and sres.stdout ~= "" then
      local decoded = rex.json.decode(sres.stdout)
      if decoded and decoded.sessions then
        for _, s in ipairs(decoded.sessions) do
          if not seen_ids[s.session_id] then
            seen_ids[s.session_id] = true
            table.insert(result, {
              session_id = s.session_id,
              label      = s.label,
              host       = endpoint,
            })
          end
        end
      end
    end
  end

  session_cache.list = result
  session_cache.time = now
  return result
end

-- Local use: reset the cache so the next alt+N re-queries hosts.
local function invalidate_session_cache()
  session_cache.list = nil
  session_cache.time = 0
end

-- Custom action: switch to the Nth entry in the aggregated session list.
-- Local sessions: queue session.select on the calling (local) client.
-- Remote sessions: resolve the Mac app's client-id on the owning server
-- *fresh* each call (Rex.app reconnects change it), then route
-- session.select there via `rex -S ... -C ... do`. Needs Remote Control
-- enabled on Rex.app. If the mac client can't be resolved we invalidate
-- the cache and bail silently rather than queueing locally (which would
-- fail with "session not found on this server").
rex.action{
  name = "session_goto",
  title = "Go to Session by Index",
  category = "DWM",
  args = { index = "integer" },
  run = function(ctx, args)
    local sessions = all_sessions()
    local target = sessions[args.index]
    if not target or target.session_id == ctx.session_id then return end
    if target.host == nil then
      rex.client.queue("session.select", { session_id = target.session_id })
      return
    end
    local mac = mac_client_on(target.host, want_label(ctx))
    if not mac then
      -- Endpoint likely went away; force a re-enumeration next press.
      session_cache.list = nil
      session_cache.time = 0
      return
    end
    rex.exec({
      REX_BIN,
      "-S", target.host,
      "-C", mac,
      "do", "session.select",
      "session_id=" .. target.session_id,
    }, { timeout = HOST_QUERY_TIMEOUT, env = EXEC_ENV })
  end,
}

-- Custom action: send the current tab (window) to the Nth session.
-- Only works when the target session is on the same (local) server, because
-- session.transfer_window moves blocks within one server. Moving a tab to a
-- remote host would require creating it anew there; we skip rather than fail.
rex.action{
  name = "tab_to_session",
  title = "Send Current Tab to Session by Index",
  category = "DWM",
  args = { index = "integer" },
  run = function(ctx, args)
    local sessions = all_sessions()
    local target = sessions[args.index]
    if not target or target.session_id == ctx.session_id then return end
    if target.host ~= nil then return end -- remote: skip (not supported)
    local view = rex.session.view{}
    if not view or not view.active_window_id then return end
    rex.call("session.transfer_window", {
      session_id    = ctx.session_id,
      window_id     = view.active_window_id,
      to_session_id = target.session_id,
      focus         = true,
    })
    rex.client.queue("session.select", { session_id = target.session_id })
  end,
}

-- Manually clear the session cache. Bind if you want a "refresh" key.
rex.action{
  name = "session_cache_reset",
  title = "Refresh Session Index",
  category = "DWM",
  run = function(ctx, args) invalidate_session_cache() end,
}

-- Diagnostic: dump what session aggregation sees to /tmp/rex-session-diag.log
rex.action{
  name = "session_diag",
  title = "Diagnose Session Aggregation",
  category = "DWM",
  run = function(ctx, args)
    invalidate_session_cache()
    local lines = { "=== session_diag at " .. os.date() .. " ===" }
    table.insert(lines, "ctx.session_id = " .. tostring(ctx.session_id))
    table.insert(lines, "REX_BIN = " .. tostring(REX_BIN))

    local h = rex.call("hosts.list")
    table.insert(lines, "--- hosts.list ---")
    if h and h.hosts then
      for _, host in ipairs(h.hosts) do
        table.insert(lines, string.format("host id=%s label=%q endpoint=%s",
          tostring(host.id), tostring(host.label),
          tostring(host.endpoints and host.endpoints[1])))
      end
    else
      table.insert(lines, "(no hosts)")
    end

    table.insert(lines, "--- local session.list ---")
    local l = rex.call("session.list")
    if l and l.sessions then
      for i, s in ipairs(l.sessions) do
        table.insert(lines, string.format("[%d] %s %q", i, s.session_id, s.label))
      end
    end

    table.insert(lines, "--- want_label(ctx) ---")
    local want = want_label(ctx)
    table.insert(lines, "ctx.client_id = " .. tostring(ctx.client_id))
    table.insert(lines, "want = " .. tostring(want) ..
      " (len=" .. tostring(want and #want or 0) .. ")")

    table.insert(lines, "--- remote endpoints ---")
    for _, ep in ipairs(list_remote_endpoints()) do
      local sres = rex.exec(
        { REX_BIN, "-S", ep, "api", "call", "session.list" },
        { timeout = 5, env = EXEC_ENV })
      local mac = mac_client_on(ep, want)
      table.insert(lines, string.format("endpoint=%s mac=%s sessions_ok=%s",
        ep, tostring(mac), tostring(sres and sres.ok)))
      -- Show every connected Rex-app client on this endpoint with its label,
      -- so we can compare byte-for-byte against `want`.
      local cres = rex.exec(
        { REX_BIN, "-S", ep, "client", "ls", "--json" },
        { timeout = 3, env = EXEC_ENV })
      if cres and cres.ok and cres.stdout and cres.stdout ~= "" then
        local cdata = rex.json.decode(cres.stdout)
        if cdata and cdata.clients then
          for _, c in ipairs(cdata.clients) do
            local info = c.info or {}
            if info.kind == "app" and info.name == "Rex"
               and c.connection_state == "connected" then
              local lbl = info.label or ""
              table.insert(lines, string.format(
                "  candidate id=%s label=%q len=%d equal_to_want=%s",
                c.client_id, lbl, #lbl, tostring(want and lbl == want)))
            end
          end
        end
      end
      if sres then
        table.insert(lines, "  sessions: " .. tostring(sres.stdout or ""):sub(1, 300))
      end
    end

    table.insert(lines, "--- aggregated all_sessions() ---")
    local agg = all_sessions()
    for i, s in ipairs(agg) do
      table.insert(lines, string.format("[%d] host=%s session=%s label=%q",
        i, tostring(s.host), tostring(s.session_id), tostring(s.label)))
    end

    local f = io.open("/tmp/rex-session-diag.log", "w")
    if f then
      f:write(table.concat(lines, "\n") .. "\n")
      f:close()
    end
  end,
}

-- The session_diag action is available from the command palette
-- (shift+cmd+p → "Diagnose Session Aggregation") and writes to
-- /tmp/rex-session-diag.log. Bind it to a key if you want quick access.

for i = 1, 9 do
  rex.bind("alt+" .. i,       "session_goto",   { index = i })
  rex.bind("alt+shift+" .. i, "tab_to_session", { index = i })
end

-- =========================================================================
-- Tabs (within a session) — cycle, create, close
-- =========================================================================
-- Rex's default cmd+1..9 still jumps to tab N inside the active session.
rex.bind("alt+shift+enter", "client.tab.new")       -- DWM mod+shift+return (new terminal)
rex.bind("alt+n",           "client.tab.next")      -- cycle forward
rex.bind("alt+p",           "client.tab.previous")  -- cycle backward
rex.bind("alt+tab",         "client.tab.next")      -- alternative forward
rex.bind("alt+shift+tab",   "client.tab.previous")  -- alternative backward

-- =========================================================================
-- Panes = DWM windows
-- =========================================================================
-- Close / zoom / float
rex.bind("alt+shift+c", "pane.close")   -- DWM mod+shift+c kill client
rex.bind("alt+enter",   "pane.zoom")    -- DWM mod+return zoom (swap master)
rex.bind("alt+m",       "pane.zoom")    -- DWM mod+m toggle fullscreen
rex.bind("alt+t",       "pane.float")   -- DWM mod+t toggle floating
rex.bind("alt+space",   "pane.balance") -- closest to DWM mod+space cycle layout

-- Focus pane by direction (vim hjkl)
rex.bind("alt+h", "pane.focus", { direction = "left" })
rex.bind("alt+j", "pane.focus", { direction = "down" })
rex.bind("alt+k", "pane.focus", { direction = "up" })
rex.bind("alt+l", "pane.focus", { direction = "right" })

-- Move/swap pane in direction (DWM mod+shift+j/k movestack, extended)
rex.bind("alt+shift+h", "pane.move", { direction = "left" })
rex.bind("alt+shift+j", "pane.move", { direction = "down" })
rex.bind("alt+shift+k", "pane.move", { direction = "up" })
rex.bind("alt+shift+l", "pane.move", { direction = "right" })

-- Splits (DWM did not have explicit splits; Rex uses them for tiling)
rex.bind("alt+d",       "pane.split", { direction = "right" })
rex.bind("alt+shift+d", "pane.split", { direction = "down" })

-- =========================================================================
-- Session management (picker / new)
-- =========================================================================
rex.bind("alt+s",       "session.switch")   -- picker (useful beyond 1..9 or by name)
rex.bind("alt+shift+s", "session.new")      -- new session

-- =========================================================================
-- Resize mode (alt+r then hjkl, Esc or Return to leave)
-- =========================================================================
rex.mode("resize", { exclusive = true })
rex.bind("alt+r", "client.mode.enter", { name = "resize" })
rex.bind("resize/h", "pane.resize", { direction = "left" })
rex.bind("resize/j", "pane.resize", { direction = "down" })
rex.bind("resize/k", "pane.resize", { direction = "up" })
rex.bind("resize/l", "pane.resize", { direction = "right" })
rex.bind("resize/shift+h", "pane.resize", { direction = "left",  amount = 15 })
rex.bind("resize/shift+j", "pane.resize", { direction = "down",  amount = 15 })
rex.bind("resize/shift+k", "pane.resize", { direction = "up",    amount = 15 })
rex.bind("resize/shift+l", "pane.resize", { direction = "right", amount = 15 })
rex.bind("resize/=",       "pane.balance")
rex.bind("resize/enter",   "client.mode.exit")
