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
    endpoints = { "https://jonathans-macbook-pro-101-rex.jackal-gamut.ts.net" },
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
