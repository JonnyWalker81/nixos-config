-- Adds the action that opens rex-picker. Put this file next to init.lua and add
--   require("rexpicker").setup{ bin = "/absolute/path/to/rex-picker", key = "alt+g" }
local M = {}

function M.setup(opts)
  rex.action{
    name = "rexpicker",
    title = "Find Session, Tab or Pane…",
    category = "Session",
    keywords = "picker search fuzzy switch jump go to number content text",
    run = function(ctx)
      local r, err = rex.exec(
        { opts.bin, "open", ctx.client_id or "", ctx.server or "", ctx.session_id or "", ctx.block_id or "" }, { timeout = 10 })
      if not r or not r.ok then error("rex-picker: " .. tostring(err or r.stderr), 0) end
    end,
  }
  if opts.key then rex.bind(opts.key, "rexpicker") end
end

return M
