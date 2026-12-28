-- Prints one JSON object per line: the machine, its panes, then their text.
local LIMIT = 512 * 1024 -- bytes of recent text read from each pane
local SHELLS = { zsh = true, bash = true, fish = true, sh = true }

local function check(r, err) if r == nil then error(tostring(err), 0) end return r end
local function emit(t) io.write(rex.json.encode(t), "\n") io.stdout:flush() end
local function short(p)
  return (p:gsub("^file://[^/]*", ""):gsub("^/Users/[^/]+", "~"):gsub("^/home/[^/]+", "~"):gsub("^~/Repositories/", ""))
end

emit{ machine = check(rex.call("server.status")).host_id }
check(rex.call("session.attach_all", { event_scope = "session" }))
local terminals = {}
for _, s in ipairs(check(rex.call("session.list")).sessions or {}) do
  local view = rex.call("session.view", { session_id = s.session_id }) -- nil if it just closed
  for tab, w in ipairs(view and view.windows or {}) do
    for _, layer in ipairs(w.layers or {}) do
      for _, b in ipairs(layer.blocks or {}) do
        if b.label ~= "rex-picker" then
          local function ask(method, args)
            return rex.call("block.method", { session_id = s.session_id, block_id = b.block_id, method = method, args = args }) or {}
          end
          local pane = {
            block = b.block_id, session = s.session_id, session_name = s.label or "", window = w.window_id, tab = tab,
            title = b.label or "pane", program = "", status = "", dir = "",
          }
          if b.flavor == "com.superlogical.terminal.shell" then
            terminals[#terminals + 1] = { block = b.block_id, ask = ask }
            local t = ask("title")
            local program = t.owner and t.owner.name or ""
            pane.program = program:match("claude") and "claude" or program
            -- Drop "user@host:" and a leading spinner glyph.
            local name = (t.title or ""):gsub("^[%w._-]+@[%w._-]+:", ""):gsub("^[\128-\255]+%s+", "")
            if name ~= "" then pane.title = short(name) end
            -- A shell's title is already its folder.
            if program ~= "" and not SHELLS[program] then pane.dir = short(ask("pwd").pwd or "") end
            for _, r in ipairs(ask("program_status").records or {}) do
              -- Records with an id are a program's background jobs.
              if not r.id then pane.status = r.state or "" end
            end
          end
          -- Rex calls an unnamed tab "Window <hex>".
          local name = w.label or ""
          pane.tab_name = (name:match("^Window %x+$") or name == pane.program) and "" or name
          emit{ pane = pane }
        end
      end
    end
  end
end
emit{ listed = true }

for _, t in ipairs(terminals) do
  local r = t.ask("format", { format = "text", trim = true, unwrap = true, max_bytes = LIMIT })
  local text = r.content
  if r.id then
    -- One reply can hold less than was asked for, so read the newest part in steps.
    local at, parts = math.max(0, r.total - LIMIT), {}
    repeat
      local part = t.ask("blob_read", { id = r.id, offset = at, max_bytes = LIMIT })
      parts[#parts + 1] = part.data
      at = at + #(part.data or "")
    until part.eof or (part.data or "") == ""
    text = table.concat(parts)
  end
  if text then emit{ block = t.block, text = text } end
end
emit{ done = true }
