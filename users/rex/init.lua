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
-- by name. Locate it lazily (at first use) rather than at config-load
-- time, because HOME may not be set in the server's load-time env.
-- Candidates cover macOS (both this user and the typical phantom path)
-- and NixOS/Linux layouts.
local _rex_bin_cache
local function rex_bin()
  -- Only cache a successfully resolved path. On "rex" fallback, retry
  -- each call so a later, better-populated env can succeed. Covers:
  --   ~/.local/bin/rex          (user symlink)
  --   ~/Library/.../Rex Server.app/.../rex  (Rex.app bundle; path varies by user)
  --   /Applications/Rex.app/Contents/MacOS/Rex  (system-wide install)
  --   /opt/homebrew/bin, /usr/local/bin, NixOS paths
  if _rex_bin_cache then return _rex_bin_cache end
  local home = os.getenv("HOME") or ""
  local candidates = {
    home ~= "" and (home .. "/.local/bin/rex") or nil,
    home ~= "" and (home .. "/.nix-profile/bin/rex") or nil,
    "/Users/phantom/.local/bin/rex",
    "/run/current-system/sw/bin/rex",
    "/etc/profiles/per-user/cipher/bin/rex",
    "/opt/homebrew/bin/rex",
    "/usr/local/bin/rex",
    "/usr/bin/rex",
    home ~= "" and (home .. "/Library/Application Support/com.superlogical.rex/RexServer/Versions/Current/Rex Server.app/Contents/MacOS/rex") or nil,
    "/Users/phantom/Library/Application Support/com.superlogical.rex/RexServer/Versions/Current/Rex Server.app/Contents/MacOS/rex",
    "/Applications/Rex.app/Contents/MacOS/Rex",
    "/Applications/Rex Beta.app/Contents/MacOS/Rex",
  }
  for _, p in ipairs(candidates) do
    if p and p ~= "" then
      local f = io.open(p, "rb")
      if f then f:close(); _rex_bin_cache = p; return p end
    end
  end
  return "rex"  -- don't poison the cache
end

-- Explicit PATH for the spawned `rex` process so it can find ssh etc.
-- ~/.local/bin is first because that's where the Rex.app-installed
-- CLI lives on macOS.
local function exec_env()
  local home = os.getenv("HOME") or ""
  return {
    PATH = table.concat({
      home ~= "" and (home .. "/.local/bin") or "/Users/phantom/.local/bin",
      home ~= "" and (home .. "/.nix-profile/bin") or "",
      "/run/current-system/sw/bin",
      "/opt/homebrew/bin",
      "/usr/local/bin",
      "/usr/bin",
      "/bin",
      "/usr/sbin",
      "/sbin",
    }, ":"),
  }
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
    { rex_bin(), "-S", server_url, "client", "ls", "--json" },
    { timeout = HOST_QUERY_TIMEOUT, env = exec_env() }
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

-- Canonical peer order. The same order on every machine means alt+N
-- indexes the same session regardless of which pane you're focused on.
-- Each peer has a stable host_id and a list of endpoint candidates;
-- we try them in order and use the first whose server.status matches
-- the expected host_id. If the running server itself is a peer, we use
-- the local API for it (fast, no round-trip). Peers unreachable from
-- the current host are skipped and their slots don't appear.
local PEERS = {
  {
    name = "mac",
    host_id = "43955bc3-ce91-4c29-9b19-2a9486ad671a",
    endpoints = { "https://phantom.jackal-gamut.ts.net" },
  },
  {
    -- From Mac, cipher is reached only through Rex.app's forwarded SSH
    -- tunnel socket (ssh:// fails from Lua context — no keychain). We
    -- discover the socket at query time by matching host_id.
    name = "cipher",
    host_id = "1361df29-e8a4-42ef-a842-90c2c4879202",
    endpoints = { "https://cipher.jackal-gamut.ts.net" },
  },
  {
    name = "shadow-labs",
    host_id = "466df20b-be3a-471b-abd6-0c76590cad0a",
    endpoints = { "shadow-labs.jackal-gamut.ts.net" },
  },
}

-- This server's own host_id, resolved lazily on first use.
-- rex.call is not allowed at config-load time, so we can't resolve at
-- startup. Cached after the first successful call.
local _self_host_id_cache
local function self_host_id()
  if _self_host_id_cache then return _self_host_id_cache end
  local s = rex.call("server.status")
  if s and s.host_id then _self_host_id_cache = s.host_id end
  return _self_host_id_cache
end

-- Probe an endpoint's host_id (nil on failure/timeout).
local function probe_host_id(endpoint)
  local r = rex.exec(
    { rex_bin(), "-S", endpoint, "api", "call", "server.status" },
    { timeout = HOST_QUERY_TIMEOUT, env = exec_env() }
  )
  if not r or not r.ok or not r.stdout or r.stdout == "" then return nil end
  local st = rex.json.decode(r.stdout)
  return st and st.host_id or nil
end

-- Enumerate forwarded SSH tunnel sockets and map them by the server's
-- host_id so we can pick the right one per peer. Mac-only; other OSes
-- lack this directory and return an empty map.
local function forwarded_socket_by_host_id()
  local m = {}
  local ssh_dir = (os.getenv("HOME") or "") .. "/Library/Application Support/rex/ssh"
  local listing = rex.exec({ "ls", ssh_dir }, { env = exec_env() })
  if not listing or not listing.ok or not listing.stdout then return m end
  for name in listing.stdout:gmatch("[^\n]+") do
    if name:match("^%x+%.sock$") then
      local url = "unix://" .. (ssh_dir .. "/" .. name):gsub(" ", "%%20")
      local hid = probe_host_id(url)
      if hid then m[hid] = url end
    end
  end
  return m
end

-- Resolve the best endpoint for a peer from the current machine.
-- Returns "self" when the peer *is* this server, a URL string otherwise,
-- or nil when the peer is unreachable from here.
local function resolve_peer(peer, socket_by_host_id)
  if peer.host_id == self_host_id() then return "self" end
  if socket_by_host_id[peer.host_id] then
    return socket_by_host_id[peer.host_id]
  end
  for _, ep in ipairs(peer.endpoints or {}) do
    if probe_host_id(ep) == peer.host_id then return ep end
  end
  return nil
end

-- Fetch sessions from a resolved endpoint. "self" uses the local API.
local function sessions_from(endpoint)
  if endpoint == "self" then
    local r = rex.call("session.list")
    return (r and r.sessions) or {}
  end
  local r = rex.exec(
    { rex_bin(), "-S", endpoint, "api", "call", "session.list" },
    { timeout = HOST_QUERY_TIMEOUT, env = exec_env() }
  )
  if not r or not r.ok or not r.stdout or r.stdout == "" then return {} end
  local d = rex.json.decode(r.stdout)
  return (d and d.sessions) or {}
end

local function all_sessions()
  local now = os.time()
  if session_cache.list and (now - session_cache.time) < SESSION_CACHE_TTL then
    return session_cache.list
  end

  local sockets = forwarded_socket_by_host_id()
  local result = {}
  local seen_ids = {}
  for _, peer in ipairs(PEERS) do
    local ep = resolve_peer(peer, sockets)
    if ep then
      local host
      if ep ~= "self" then host = ep end
      for _, s in ipairs(sessions_from(ep)) do
        if not seen_ids[s.session_id] then
          seen_ids[s.session_id] = true
          table.insert(result, {
            session_id = s.session_id,
            label      = s.label,
            host       = host,
            peer       = peer.name,
          })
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

-- Resolve this server's primary listener URL (used to route session.select
-- for local-peer sessions through the same `rex -S ... -C ... do` path as
-- remote-peer sessions). Cached after the first successful lookup.
local _local_endpoint_cache
local function local_server_endpoint()
  if _local_endpoint_cache then return _local_endpoint_cache end
  local s = rex.call("server.status")
  if s and s.listeners then
    for _, l in ipairs(s.listeners) do
      if l.primary and l.endpoint then
        _local_endpoint_cache = l.endpoint
        return _local_endpoint_cache
      end
    end
  end
  return nil
end

-- Custom action: switch to the Nth entry in the aggregated session list.
-- Unified path: always shell out to `rex -S endpoint -C mac-client do
-- session.select`. For a local-peer target we use this server's own
-- primary listener URL and ctx.client_id directly; for a remote-peer
-- target we use the resolved peer endpoint and look up that server's
-- Mac-app client-id by label. Needs Remote Control enabled on Rex.app.
rex.action{
  name = "session_goto",
  title = "Go to Session by Index",
  category = "DWM",
  args = { index = "integer" },
  run = function(ctx, args)
    local sessions = all_sessions()
    local target = sessions[args.index]
    if not target or target.session_id == ctx.session_id then return end

    local endpoint, mac
    if target.host == nil then
      -- Local-peer target: route through this server + this client.
      endpoint = local_server_endpoint()
      mac = ctx.client_id
    else
      endpoint = target.host
      mac = mac_client_on(target.host, want_label(ctx))
    end
    if not endpoint or not mac then
      session_cache.list = nil
      session_cache.time = 0
      return
    end
    rex.exec({
      rex_bin(),
      "-S", endpoint,
      "-C", mac,
      "do", "session.select",
      "session_id=" .. target.session_id,
    }, { timeout = HOST_QUERY_TIMEOUT, env = exec_env() })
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
    table.insert(lines, "HOME = " .. tostring(os.getenv("HOME")))
    table.insert(lines, "rex_bin() = " .. tostring(rex_bin()))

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

    table.insert(lines, "--- canonical peers ---")
    table.insert(lines, "self_host_id() = " .. tostring(self_host_id()))
    local sockets = forwarded_socket_by_host_id()
    for hid, url in pairs(sockets) do
      table.insert(lines, "  socket[" .. hid .. "] = " .. url)
    end
    for _, peer in ipairs(PEERS) do
      local ep = resolve_peer(peer, sockets)
      local sess = ep and sessions_from(ep) or {}
      table.insert(lines, string.format("peer=%s host_id=%s resolved=%s sessions=%d",
        peer.name, peer.host_id, tostring(ep), #sess))
      for _, s in ipairs(sess) do
        table.insert(lines, string.format("  - %s %q", s.session_id, s.label))
      end
    end

    table.insert(lines, "--- aggregated all_sessions() ---")
    local agg = all_sessions()
    for i, s in ipairs(agg) do
      table.insert(lines, string.format("[%d] peer=%s host=%s session=%s label=%q",
        i, tostring(s.peer), tostring(s.host), tostring(s.session_id), tostring(s.label)))
    end

    local f = io.open("/tmp/rex-session-diag.log", "w")
    if f then
      f:write(table.concat(lines, "\n") .. "\n")
      f:close()
    end
  end,
}

-- Forward ports from this machine to the same ports on a host's localhost,
-- like `rex -S host forward new -L port:localhost:port`. Ports that already
-- have a forward are skipped, so the action is safe to repeat. The forwards
-- outlive the action; close them with `rex -S host forward close`.
local function forward_ports(host, ports)
  local opts = { timeout = 8, env = exec_env() }
  local r = rex.exec({ rex_bin(), "-S", host, "forward", "ls", "--json" }, opts)
  if not r or not r.ok then return nil, "cannot reach " .. host end
  local listed = r.stdout ~= "" and rex.json.decode(r.stdout) or nil
  local have = {}
  for _, f in ipairs(listed and listed.forwards or {}) do
    local port = f.state == "active" and f.direction == "local"
      and f.listen and f.listen:match(":(%d+)$")
    if port then have[tonumber(port)] = true end
  end

  local argv = { rex_bin(), "-S", host, "forward", "new" }
  local missing = 0
  for _, port in ipairs(ports) do
    if not have[port] then
      argv[#argv + 1] = "-L"
      argv[#argv + 1] = port .. ":localhost:" .. port
      missing = missing + 1
    end
  end
  if missing == 0 then return 0 end

  -- A forward is a block in a session, and the CLI refuses to guess which
  -- one when the host has several.
  local s = rex.exec({ rex_bin(), "-S", host, "ls", "--json" }, opts)
  local sessions = s and s.ok and s.stdout ~= "" and rex.json.decode(s.stdout) or nil
  local session_id = sessions and sessions.sessions and sessions.sessions[1]
    and sessions.sessions[1].session_id
  if not session_id then
    local n = rex.exec({ rex_bin(), "-S", host, "new", "forwards", "--json" }, opts)
    local created = n and n.ok and n.stdout ~= "" and rex.json.decode(n.stdout) or nil
    session_id = created and created.session_id
  end
  if not session_id then return nil, "no session on " .. host end
  argv[#argv + 1] = "-s"
  argv[#argv + 1] = session_id

  local handle, err = rex.exec.start(argv, { detach = true, env = exec_env() })
  if not handle then return nil, err end
  return missing
end

-- Komodo dev site on the contabo VPS: UI on 3000, API on 3001.
rex.action{
  name = "komodo_forward",
  title = "Forward Komodo Ports from contabo (3000, 3001)",
  category = "Host",
  run = function(ctx, args)
    local started, err = forward_ports("contabo", { 3000, 3001 })
    if not started then error("komodo_forward: " .. tostring(err)) end
  end,
}
rex.bind("alt+shift+f", "komodo_forward")

-- The session_diag action is available from the command palette
-- (shift+cmd+p → "Diagnose Session Aggregation") and writes to
-- /tmp/rex-session-diag.log. Bind it to a key if you want quick access.

for i = 1, 9 do
  -- 1 is the Mac, 2 contabo, 4 Slack and 5 mail: see "Go to a host" and
  -- "Slack and mail".
  if i ~= 1 and i ~= 2 and i ~= 4 and i ~= 5 then
    rex.bind("alt+" .. i,     "session_goto",   { index = i })
  end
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

-- A DiffBandit review in Neovim is one pane with several windows, and names the
-- current one in its title: files, left or right. alt+h and alt+l move between
-- those, and leave the pane from the outer ones. Anywhere else, or if Rex can't
-- tell, they focus the next pane as usual.
rex.action{
  name = "focus_side",
  title = "Focus Left or Right",
  category = "DWM",
  args = { direction = "string" },
  run = function(ctx, args)
    local terminal = "com.superlogical.terminal"
    local left = args.direction == "left"
    local ok, sent = pcall(function()
      local t = rex.block.call(terminal, "title", { block_id = ctx.block_id })
      local side = t and (t.title or ""):match("^DiffBandit: (%a+)$")
      if not side or side == (left and "files" or "right") then return false end
      return rex.block.call(terminal, "write", { block_id = ctx.block_id, data = left and "\27h" or "\27l" }) ~= nil
    end)
    if not (ok and sent) then
      rex.client.queue("pane.focus", { direction = args.direction })
    end
  end,
}

-- Focus pane by direction (vim hjkl)
rex.bind("alt+h", "focus_side", { direction = "left" })
rex.bind("alt+j", "pane.focus", { direction = "down" })
rex.bind("alt+k", "pane.focus", { direction = "up" })
rex.bind("alt+l", "focus_side", { direction = "right" })

-- Move/swap pane in direction (DWM mod+shift+j/k movestack, extended)
rex.bind("alt+shift+h", "pane.move", { direction = "left" })
rex.bind("alt+shift+j", "pane.move", { direction = "down" })
rex.bind("alt+shift+k", "pane.move", { direction = "up" })
rex.bind("alt+shift+l", "pane.move", { direction = "right" })

-- Splits (DWM did not have explicit splits; Rex uses them for tiling)
rex.bind("alt+d",       "pane.split", { direction = "right" })
rex.bind("alt+shift+d", "pane.split", { direction = "down" })

-- =========================================================================
-- Session management (picker / cycle / new)
-- These are client actions, so they work from ANY pane regardless of
-- which server owns it — the picker and cycle always use Rex.app's own
-- knowledge of every connected session.
-- =========================================================================
rex.bind("alt+s",       "session.switch")   -- fuzzy picker across every session
rex.bind("alt+shift+s", "session.new")      -- new session
rex.bind("alt+]",       "session.next")     -- cycle to next session
rex.bind("alt+[",       "session.previous") -- cycle to previous session

-- =========================================================================
-- Find Tab: every tab on every connected machine, named by what is in it
-- =========================================================================
-- Tabs that need an answer come first, then failed, finished, working and
-- idle programs (newest first), then plain shells.
local TAB_STATUS = { -- program state -> { sort rank, text shown }
  blocked = { 1, "needs you" },
  error   = { 2, "failed" },
  done    = { 3, "done" },
  working = { 4, "working" },
  idle    = { 5, "idle" },
}
local PROGRAM_RANK, SHELL_RANK = 6, 7
local SHELLS = { zsh = true, bash = true, fish = true, sh = true }
local TAB_HOSTS = {} -- host_id -> the short name used in PEERS
for _, peer in ipairs(PEERS) do TAB_HOSTS[peer.host_id] = peer.name end

local function short_path(p)
  p = p:gsub("^/Users/[^/]+", "~"):gsub("^/home/[^/]+", "~")
  return (p:gsub("^~/Repositories/", ""))
end

local function describe_pane(call, session_id, block, focused)
  local function ask(method)
    return call("block.method", { session_id = session_id, block_id = block.block_id, method = method }) or {}
  end
  local pane = { name = block.label or "pane", rank = SHELL_RANK, at = "", focused = focused }
  if block.flavor ~= "com.superlogical.terminal.shell" then return pane end

  local title = ask("title")
  local name = (title.title or ""):gsub("^[%w._-]+@[%w._-]+:", "")
  -- Drop a leading spinner or status glyph (any non-ASCII character).
  name = name:gsub("^[\128-\255]+%s+", "")
  if name ~= "" then pane.name = short_path(name) end
  local program = title.owner and title.owner.name or ""
  if program ~= "" and not SHELLS[program] then
    pane.rank = PROGRAM_RANK
    pane.program = program:match("claude") and "claude" or program
    -- A shell's title is already its folder; a program's usually isn't.
    local dir = (ask("pwd").pwd or ""):gsub("^file://[^/]*", "")
    pane.dir = short_path(dir)
  end
  for _, r in ipairs(ask("program_status").records or {}) do
    -- Records with an id are a program's background jobs, not the program.
    local status = not r.id and TAB_STATUS[r.state]
    if status then
      pane.rank, pane.status, pane.at = status[1], status[2], r.updated_at or ""
    end
  end
  return pane
end

local function collect_tabs(call, host, tabs)
  local list, err = call("session.list")
  if not list then return err end
  for _, s in ipairs(list.sessions or {}) do
    local view = call("session.view", { session_id = s.session_id })
    for i, w in ipairs(view and view.windows or {}) do
      local panes = {}
      for _, layer in ipairs(w.layers or {}) do
        for _, b in ipairs(layer.blocks or {}) do
          table.insert(panes, describe_pane(call, s.session_id, b, b.block_id == w.focused_block_id))
        end
      end
      table.sort(panes, function(a, b)
        if a.rank ~= b.rank then return a.rank < b.rank end
        return a.focused and not b.focused
      end)
      if panes[1] then
        table.insert(tabs, {
          host = host, session_id = s.session_id, session = s.label,
          window_id = w.window_id, index = i, panes = panes, order = #tabs,
          -- Rex calls an unnamed tab "Window <hex>".
          label = not (w.label or ""):match("^Window %x+$") and w.label or nil,
        })
      end
    end
  end
end

local function tab_item(tab)
  local main = tab.panes[1]
  local title = main.name
  if tab.label and tab.label ~= main.program then
    title = tab.label .. ": " .. title
  elseif not main.program then
    -- Many shells share a folder, so say whose shell it is.
    title = tab.session .. ": " .. title
  end
  local about = { tab.host, tab.session .. " #" .. tab.index }
  if main.dir and main.dir ~= "" then table.insert(about, main.dir) end
  if #tab.panes > 1 then table.insert(about, #tab.panes .. " panes") end
  return {
    id = tab.window_id, title = title, subtitle = table.concat(about, "  ·  "),
    icon = main.program == "claude" and "star" or main.program and "code" or "terminal",
    detail = main.status or main.program,
  }
end

-- The Rex app that ran the action, as the server behind `call` knows it.
local function app_client_on(call, label)
  local list = call("client.list") or {}
  for _, c in ipairs(list.clients or {}) do
    local info = c.info or {}
    if info.kind == "app" and info.label == label and c.connection_state == "connected" then
      return c.client_id
    end
  end
end

-- Show a tab in the app that ran the action. `call` reaches the server that
-- has the tab, or is nil when that is this server.
local function go_to_tab(ctx, call, host, target)
  if not call then
    rex.client.queue("session.select", target)
    return
  end
  -- Another machine's session: ask the app through that machine's server.
  local me = rex.call("client.inspect", { client_id = ctx.client_id })
  local label = me and me.client and me.client.info and me.client.info.label
  local app = app_client_on(call, label)
  if not app then error("this app isn't connected to " .. host, 0) end
  local _, err = call("client.perform", { client_id = app, action = "session.select", args = target })
  if err ~= nil then error(tostring(err), 0) end
end

rex.action{
  name = "find_tab",
  title = "Find Tab…",
  category = "Tabs",
  keywords = "search switch jump claude session window",
  args = { list = "boolean?" }, -- list=true returns the rows without asking
  run = function(ctx, args)
    local self_status = rex.call("server.status")
    local tabs, seen = {}, { [self_status.host_id] = true }
    collect_tabs(rex.call, TAB_HOSTS[self_status.host_id] or "here", tabs)
    for _, host in ipairs(rex.servers()) do
      local call = rex.server(host).call
      -- The app's connections already see every session. Never do this for
      -- them: it would replace the events the app asked for.
      if ctx.origin ~= "key" and ctx.origin ~= "palette" then
        call("session.attach_all", { event_scope = "session" })
      end
      local st = call("server.status")
      if st and not seen[st.host_id] then
        seen[st.host_id] = true
        local first = #tabs + 1
        collect_tabs(call, TAB_HOSTS[st.host_id] or host, tabs)
        for i = first, #tabs do tabs[i].call = call end
      end
    end
    table.sort(tabs, function(a, b)
      local x, y = a.panes[1], b.panes[1]
      if x.rank ~= y.rank then return x.rank < y.rank end
      if x.at ~= y.at then return x.at > y.at end
      return a.order < b.order
    end)

    local items, by_id = {}, {}
    for _, tab in ipairs(tabs) do
      by_id[tab.window_id] = tab
      table.insert(items, tab_item(tab))
    end
    if args.list then return { items = items } end

    local id, why, detail = rex.ui.pick{ title = "Find Tab", placeholder = "Topic, PR, session or folder", items = items }
    if id == nil then
      if why ~= "cancelled" then error("find_tab: " .. why .. " " .. (detail or ""), 0) end
      return
    end
    local tab = by_id[id]
    go_to_tab(ctx, tab.call, tab.host, { session_id = tab.session_id, window_id = id })
  end,
}

-- =========================================================================
-- rex-scout: any pane on any machine, by number, title or the text in it
-- (https://github.com/JonnyWalker81/rex-scout)
-- =========================================================================
-- Takes alt+g where it is installed (~/.local/bin/rex-scout and
-- ~/.config/rex/rexscout.lua, linked by users/common/dotfiles.nix). Find Tab
-- stays in the palette, and keeps the key on machines without the picker.
do
  local home = os.getenv("HOME") or ""
  local bin = home .. "/.local/bin/rex-scout"
  local file = io.open(bin, "r")
  if file then file:close() end
  local ok, scout = pcall(dofile, home .. "/.config/rex/rexscout.lua")
  if file and ok and type(scout) == "table" then
    scout.setup{ bin = bin, key = "alt+g" }
  else
    rex.bind("alt+g", "find_tab")
  end
end

-- =========================================================================
-- Go to a host: its first session, from anywhere
-- =========================================================================
-- Runs on this machine, connected to the host: picks the session and asks the
-- app, by its label, to show it. One connection keeps the key quick.
local GO_TO_HOST = [[
local label = rex.args.label
local skip = {}
for name in (rex.args.skip or ""):gmatch("[^,]+") do skip[name] = true end
local app, at
for _, c in ipairs(rex.call("client.list").clients or {}) do
  local info = c.info or {}
  if info.kind == "app" and info.label == label and c.connection_state == "connected"
     and (not at or (c.connected_at or "") > at) then
    app, at = c.client_id, c.connected_at or ""
  end
end
if not app then error("this app isn't connected to it", 0) end
local id
for _, s in ipairs(rex.call("session.list").sessions or {}) do
  if not skip[s.label] then id = s.session_id; break end
end
if not id then
  local made, err = rex.call("session.create", { label = "main", initial_windows = {
    { layout = rex.layout.block{ flavor = "com.superlogical.terminal.shell" } },
  } })
  if not made then error(tostring(err), 0) end
  id = made.session_id
end
local _, err = rex.call("client.perform", {
  client_id = app, action = rex.args.action or "session.select", args = { session_id = id },
})
if err ~= nil then error(tostring(err), 0) end
return { session_id = id }
]]

-- host nil is this machine. skip: labels of sessions to pass over, comma-separated.
local function go_to_host(ctx, host, skip)
  local name = host or "this Mac"
  local opts = { timeout = 10, env = exec_env() }
  -- The CLI, not rex.call: that goes to the focused session's machine.
  local r = rex.exec({ rex_bin(), "--autostart=false", "client", "ls", "--json" }, opts)
  local list = r and r.ok and rex.json.decode(r.stdout) or {}
  local label
  for _, c in ipairs(list.clients or {}) do
    if c.client_id == ctx.client_id then label = c.info and c.info.label end
  end
  if not label then error(name .. ": can't tell which app asked", 0) end

  local argv = { rex_bin(), "--autostart=false" }
  if host then table.insert(argv, "-S"); table.insert(argv, host) end
  for _, a in ipairs({ "do", "-e", GO_TO_HOST, "label=" .. label, "skip=" .. skip }) do
    table.insert(argv, a)
  end
  local err
  r, err = rex.exec(argv, opts)
  if not r or not r.ok then error(name .. ": " .. tostring(err or r.stderr), 0) end
end

rex.action{
  name = "mac_go",
  title = "Go to this Mac",
  category = "Host",
  keywords = "local phantom host",
  -- Slack and mail have their own keys.
  run = function(ctx, args) go_to_host(ctx, nil, "Slack,aerc,Mail") end,
}

rex.action{
  name = "contabo_go",
  title = "Go to contabo",
  category = "Host",
  keywords = "vps server remote",
  run = function(ctx, args) go_to_host(ctx, "contabo", "sync-rebuild") end, -- scripts/sync-rebuild.sh's session
}

rex.bind("alt+1", "mac_go")
rex.bind("alt+2", "contabo_go")

-- =========================================================================
-- Slack and mail: slack-rex and rex-mail on the Mac, from anywhere
-- =========================================================================
-- Goes to the tab the app is running in. If it isn't running, starts it in the
-- session named after it, creating that session when needed. (Quitting an app
-- closes its tab but leaves the session.)
local APP_HOST = PEERS[1] -- mac: the only machine with these apps and accounts
local APPS = {
  slack = {
    action = "slack_go", label = "Slack",
    command = "exec slack-rex tui", program = "^slack%-rex",
    tiled = true, -- slack-rex's own pop-up overlay is also labelled Slack
  },
  aerc = {
    action = "aerc_open", label = "aerc",
    command = "exec aerc", program = "^%.?aerc",
  },
  -- rex-mail is a block of its own flavor, not a program in a terminal.
  mail = {
    action = "mail_go", label = "Mail",
    flavor = "dev.rexmail.inbox",
  },
}

local function runs_app(call, app, session_id, block)
  -- The label marks panes started below, whose program Rex can report as the
  -- `login` that wraps it.
  if block.label == app.label then return true end
  if app.flavor then return block.flavor == app.flavor end
  if block.flavor ~= "com.superlogical.terminal.shell" then return false end
  local t = call("block.method", { session_id = session_id, block_id = block.block_id, method = "title" })
  return ((t and t.owner and t.owner.name) or ""):match(app.program) ~= nil
end

-- The tab running the app, preferring the app's own session, and that
-- session's id.
local function find_app(call, app)
  local list, err = call("session.list")
  if not list then error(app.label .. ": " .. tostring(err), 0) end
  local tab, app_session
  for _, s in ipairs(list.sessions or {}) do
    local own = (s.label or ""):lower() == app.label:lower()
    if own then app_session = app_session or s.session_id end
    local view = call("session.view", { session_id = s.session_id })
    for _, w in ipairs(view and view.windows or {}) do
      for _, layer in ipairs(w.layers or {}) do
        if layer.kind == "tiled" or not app.tiled then
          for _, b in ipairs(layer.blocks or {}) do
            if (own or not tab) and runs_app(call, app, s.session_id, b) then
              tab = { session_id = s.session_id, window_id = w.window_id }
              if own then return tab, app_session end
            end
          end
        end
      end
    end
  end
  return tab, app_session
end

local function start_app(call, app, session_id)
  -- A block of its own flavor names its tab itself, which a label would hide.
  local window_label = not app.flavor and app.label or nil
  local layout = app.flavor and rex.layout.block{ flavor = app.flavor }
    or rex.layout.block{
      flavor = "com.superlogical.terminal.shell",
      label = app.label,
      -- A login shell, for PATH, EDITOR and XDG_CONFIG_HOME.
      options = { command = { "/bin/zsh", "-lc", app.command }, shell = "none" },
    }
  local res, err
  if session_id then
    res, err = call("session.new_window", { session_id = session_id, window_label = window_label, layout = layout })
  else
    res, err = call("session.create", {
      label = app.label, initial_windows = { { window_label = window_label, layout = layout } },
    })
    session_id = res and res.session_id
  end
  if not res then error(app.label .. ": " .. tostring(err), 0) end
  return { session_id = session_id, window_id = res.window_id }
end

local function go_to_app(ctx, app)
  -- The Mac app runs this from the Mac's config even while a session on another
  -- machine is focused, but rex.call then goes to that machine. Run the action
  -- again from the Mac's own rex, for the same app, so its calls stay here.
  if ctx.server then
    local r, err = rex.exec(
      { rex_bin(), "--autostart=false", "-C", ctx.client_id, "do", app.action },
      { timeout = 15, env = exec_env() })
    if not r or not r.ok then error(app.label .. ": " .. tostring(err or r.stderr), 0) end
    return
  end

  -- Rex for iOS runs it from the config of the machine that has the session.
  local remote
  local here = rex.call("server.status")
  if not here or here.host_id ~= APP_HOST.host_id then
    for _, host in ipairs(rex.servers()) do
      local call = rex.server(host).call
      local st = call("server.status")
      if st and st.host_id == APP_HOST.host_id then remote = call; break end
    end
    if not remote then error(app.label .. ": this app isn't connected to " .. APP_HOST.name, 0) end
  end
  local call = remote or rex.call
  local tab, session_id = find_app(call, app)
  go_to_tab(ctx, remote, APP_HOST.name, tab or start_app(call, app, session_id))
end

rex.action{
  name = "slack_go",
  title = "Slack: Go to Slack",
  category = "Slack",
  keywords = "chat messages",
  run = function(ctx, args) go_to_app(ctx, APPS.slack) end,
}

rex.action{
  name = "aerc_open",
  title = "Mail: Go to aerc",
  category = "Mail",
  keywords = "email gmail inbox",
  run = function(ctx, args) go_to_app(ctx, APPS.aerc) end,
}

rex.bind("alt+4", "slack_go")
-- aerc keeps its action, in the palette as "Mail: Go to aerc", but no key:
-- alt+5 went to rex-mail.

-- rex-mail in its own Mail session, found or started the way aerc is. The
-- plugin itself is declared at the end of this file.
rex.action{
  name = "mail_go",
  title = "Mail: Go to rex-mail",
  category = "Mail",
  keywords = "email gmail inbox rexmail",
  run = function(ctx, args) go_to_app(ctx, APPS.mail) end,
}

rex.bind("alt+5", "mail_go")
rex.bind("alt+cmd+e", "mail_go")

-- =========================================================================
-- Web browser: Carbonyl in a split pane
-- =========================================================================
-- `Browse…` opens carbonyl as a new horizontal split beside the focused pane.
-- Invoke via Command Palette (shift+cmd+p → "Browse…") for Rex.app to prompt
-- for the URL string. Bound to alt+b for a quick launch at the default start
-- page; redo via palette whenever you want to pick a specific URL.
local BROWSE_DEFAULT_URL = "https://duckduckgo.com"

local function normalize_browse_url(raw)
  if not raw or raw == "" then return BROWSE_DEFAULT_URL end
  -- Trim ASCII whitespace.
  local url = raw:gsub("^%s+", ""):gsub("%s+$", "")
  if url == "" then return BROWSE_DEFAULT_URL end
  -- Already carries a scheme or an about: URI.
  if url:match("^%a[%w+.-]*://") or url:match("^about:") then return url end
  -- Looks like a bare host or host/path -> https.
  if url:match("^[%w%._%-]+%.[%w]") then return "https://" .. url end
  -- Anything else: hand it to carbonyl as a search query via DuckDuckGo.
  return "https://duckduckgo.com/?q=" .. url:gsub(" ", "+")
end

rex.action{
  name = "browse",
  title = "Browse…",
  category = "Web",
  args = { url = "string" },
  run = function(ctx, args)
    local url = normalize_browse_url(args and args.url or "")
    rex.call("session.new_split", {
      session_id = ctx.session_id,
      direction  = "horizontal",
      side       = "after",
      ratio      = 0.5,
      focus      = true,
      layout = {
        block = {
          flavor  = "com.superlogical.terminal.shell",
          label   = "carbonyl",
          options = { command = { "carbonyl", url } },
        },
      },
    })
  end,
}

rex.bind("alt+b", "browse", { url = BROWSE_DEFAULT_URL })

-- =========================================================================
-- File browser and viewer (built into Rex 1.1+)
-- =========================================================================
-- Opens beside the focused pane, in that pane's directory. With a path, a
-- folder opens in the browser and a file in the viewer; `rv` in shell.nix
-- passes one. Servers older than 1.1 lack both blocks and report not_found.
rex.action{
  name = "files",
  title = "File Browser",
  category = "Files",
  keywords = "viewer open browse folder",
  args = { path = "string?" },
  run = function(ctx, args)
    local path = args.path
    local pane = rex.block()
    -- Only terminals have list_dir; from any other pane, start at home.
    local dir = pane and pane:list_dir{ path = path or "", limit = 1 }
    if path and dir and dir.status == "missing" then
      error("no such file or folder: " .. path, 0)
    end

    local block
    if path and dir and dir.status == "not_dir" then
      block = { flavor = "com.superlogical.viewer.file", options = { path = dir.path } }
    else
      block = {
        flavor  = "com.superlogical.fs.browser",
        options = { working_dir = dir and dir.status == "ok" and dir.path or path or "~" },
      }
    end

    local _, err = rex.session.new_split{
      anchor_id = ctx.block_id,
      direction = "horizontal",
      side      = "after",
      focus     = true,
      layout    = rex.layout.block(block),
    }
    if err ~= nil then error(err, 0) end
  end,
}

rex.bind("alt+f", "files")

-- Enter in the file browser always opens Rex's own viewer: Rex picks a viewer
-- from the file types a plugin claims, and Leaf 0.22 claims none. So alt+o
-- opens the selected file in Leaf (PDFs, Markdown, Office files, pictures,
-- spreadsheets, code), beside the browser. In any other pane the key goes to
-- the program there. The pane runs on the browser's machine, hence $HOME.
local LEAF_OPEN = [[
leaf="$HOME/.local/bin/leaf"
[ -x "$leaf" ] && exec "$leaf" open "$1"
printf 'Leaf is not installed on %s. Press Enter to close. ' "$(uname -n)"
read -r _
]]

-- The entry selected in a file browser, or nil when block_id is another pane.
local function browser_selection(block_id)
  if not block_id then return nil end
  local ok, res = pcall(rex.block.call, "com.superlogical.fs", "selected", { block_id = block_id })
  if not ok or type(res) ~= "table" then return nil end
  return res.items and res.items[1] or {}
end

local function open_in_leaf(ctx, item)
  if not item.path then error("nothing is selected", 0) end
  if item.kind == "directory" or item.mime == "inode/directory" then
    error("select a file, not a folder", 0)
  end
  local _, err = rex.session.new_split{
    anchor_id = ctx.block_id,
    direction = "horizontal",
    side      = "after",
    focus     = true,
    layout    = rex.layout.block{
      flavor  = "com.superlogical.terminal.shell",
      label   = item.name,
      options = { command = { "/bin/sh", "-c", LEAF_OPEN, "leaf", item.path } },
    },
  }
  if err ~= nil then error(err, 0) end
end

rex.action{
  name = "files_leaf",
  title = "Open Selected File in Leaf",
  category = "Files",
  keywords = "viewer pdf markdown preview document",
  run = function(ctx)
    local item = browser_selection(ctx.block_id)
    if not item then error("focus a file browser first (alt+f)", 0) end
    open_in_leaf(ctx, item)
  end,
}

rex.bind("alt+o", function(ctx)
  local item = browser_selection(ctx.block_id)
  if not item then return false end
  open_in_leaf(ctx, item)
  return true
end)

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

-- =========================================================================
-- neorex (Rex-native Neovim frontend)
-- =========================================================================
-- neorex copies its prompt action to ~/.local/state/neorex/rex.lua each time
-- it starts, and has Rex reload when that copy changes. Rex only lets actions
-- from its own config open prompts, so neorex's Rex-native pickers and
-- vim.ui.select/input need the file loaded here. pcall keeps this a no-op on
-- servers where neorex has never run. HOME is checked first: a nil
-- concatenation would raise outside the pcall (see rex_bin above).
local neorex_home = os.getenv("HOME")
if neorex_home then
  pcall(dofile, neorex_home .. "/.local/state/neorex/rex.lua")
end

-- =========================================================================
-- slack-rex (Slack in the terminal, https://github.com/kvkenyon/slack-rex)
-- =========================================================================
-- `slack-rex rex-install` writes ~/.config/rex/slack.lua, outside this repo.
-- pcall keeps this a no-op on machines where slack-rex isn't installed.
-- alt+cmd+l Slack session, +s inbox and reply, +m send, +k overlay, +o pop out.
local slack_home = os.getenv("HOME")
if slack_home then
  local ok, slack = pcall(dofile, slack_home .. "/.config/rex/slack.lua")
  if ok and type(slack) == "table" then
    local slack_bin = slack_home .. "/.local/bin/slack-rex"
    slack.setup({ bin = slack_bin })
    -- Lets Rex reopen Slack panes after a restart.
    rex.set("resume.trust.slack_rex", {
      command = { slack_bin, "tui" },
      flags = {
        ["--team"]    = { "keep", values = 1 },
        ["--channel"] = { "keep", values = 1 },
        ["--thread"]  = { "keep", values = 1 },
      },
    })
  end
end

-- =========================================================================
-- rex-mail (email as a Rex block, https://github.com/JonnyWalker81/rex-mail)
-- =========================================================================
-- The module and binary live outside this repo, as slack-rex's do:
-- ~/.config/rex/rexmail.lua and ~/.local/bin/rex-mail. Accounts are in
-- ~/.config/rex-mail/config.toml, which holds no passwords. Both checks keep
-- this a no-op on machines where rex-mail isn't installed.
-- alt+5 and alt+cmd+e go to the Mail session (mail_go, above), alt+cmd+shift+e opens
-- mail as an overlay and alt+cmd+a picks the account. The palette lists the
-- rest under Mail.
local mail_home = os.getenv("HOME")
if mail_home then
  local mail_bin = mail_home .. "/.local/bin/rex-mail"
  local mail_bin_file = io.open(mail_bin, "r")
  if mail_bin_file then
    mail_bin_file:close()
    local ok, rexmail = pcall(dofile, mail_home .. "/.config/rex/rexmail.lua")
    if ok and type(rexmail) == "table" then
      rexmail.setup({
        bin = mail_bin,
        keys = { float = "alt+cmd+shift+e", account = "alt+cmd+a" },
      })
    end
  end
end

-- =========================================================================
-- Leaf (document viewer, https://github.com/DeepanshuMishraa/leaf)
-- =========================================================================
-- Adds Leaf's actions to the palette: open documents, look up docs, review
-- diffs and pull requests, read aloud. users/common/dotfiles.nix links the
-- plugin and the binary. alt+o in the file browser is defined above (files_leaf).
local leaf_home = os.getenv("HOME")
if leaf_home then
  local leaf_bin = leaf_home .. "/.local/bin/leaf"
  local leaf_file = io.open(leaf_bin, "r")
  if leaf_file then
    leaf_file:close()
    local ok, leaf = pcall(dofile, leaf_home .. "/.config/rex/leaf.lua")
    if ok and type(leaf) == "table" then
      leaf.setup({ bin = { leaf_bin } })
    end
  end
end

-- =========================================================================
-- Plannotator TUI (https://github.com/plannotator/plannotator-tui)
-- =========================================================================
-- Comment on an agent's plan or reply and send the notes back to it. Run these
-- from the agent's pane; the review opens in its own tab.
-- shift+cmd+o picks a recent reply, alt+shift+cmd+o opens the newest one,
-- ctrl+cmd+o opens the pane's folder (plans saved as files) and ctrl+cmd+p
-- picks changes to review. The palette lists the rest under Annotate.
local annotate_home = os.getenv("HOME")
if annotate_home then
  local annotate_bin = annotate_home .. "/.local/bin/plannotator-tui"
  local annotate_file = io.open(annotate_bin, "r")
  if annotate_file then
    annotate_file:close()
    local ok, annotate = pcall(dofile, annotate_home .. "/.config/rex/plannotator/annotate.lua")
    if ok and type(annotate) == "table" then
      annotate.setup({ bin = annotate_bin })
    end
  end
end
