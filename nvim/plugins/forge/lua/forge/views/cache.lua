local control_keys = require("forge.shared.command_specs").controls
local rpc = require("forge.rpc")
local M = {}

local sections = {
  { "syntax", "Tree-sitter" },
  { "diff", "Diff" },
  { "git", "Git" },
  { "plan", "Plans (all live sessions)" },
}

---@param snapshot table<string, table<string, integer>>
---@return string[]
local function render(snapshot)
  local lines = { "Forge cache entries                       r refresh   q close" }
  for _, section in ipairs(sections) do
    local counts = snapshot[section[1]]
    lines[#lines + 1] = ""
    lines[#lines + 1] = section[2]
    for _, key in ipairs(vim.fn.sort(vim.tbl_keys(counts))) do
      local label = key:gsub("_", " "):gsub("^%l", string.upper)
      lines[#lines + 1] = ("  %-28s %10d"):format(label, counts[key])
    end
  end
  return lines
end

---Show a point-in-time snapshot of the current host's analysis caches.
---@return integer
function M.open()
  local buffer = vim.api.nvim_create_buf(false, true)
  vim.api.nvim_buf_set_name(buffer, "Cache://" .. buffer)
  vim.bo[buffer].bufhidden = "wipe"
  vim.bo[buffer].swapfile = false
  require("forge.window_presentation").attach(buffer, {
    number = false, relativenumber = false, signcolumn = "no", foldcolumn = "0", statuscolumn = "",
    wrap = false, foldenable = false, conceallevel = 0, virtualedit = "",
  })

  ---@param lines string[]
  local function publish(lines)
    vim.bo[buffer].readonly = false
    vim.bo[buffer].modifiable = true
    vim.api.nvim_buf_set_lines(buffer, 0, -1, false, lines)
    vim.bo[buffer].modified = false
    vim.bo[buffer].modifiable = false
    vim.bo[buffer].readonly = true
  end

  local generation = 0
  local function refresh()
    generation = generation + 1
    local current = generation
    rpc.cache_usage({}, function(result, failure)
      if current ~= generation or not vim.api.nvim_buf_is_valid(buffer) then return end
      if failure or not result then
        local message = failure or "Missing cache snapshot"
        publish(vim.list_extend({ "Cache request failed. Press r to retry." }, vim.split(message, "\n")))
        vim.notify(message, vim.log.levels.ERROR, { title = "ForgeCache" })
        return
      end
      publish(render(result))
    end)
  end

  publish({ "Reading Forge caches…" })
  vim.api.nvim_win_set_buf(0, buffer)
  vim.keymap.set("n", control_keys.refresh_cache, refresh, { buffer = buffer, nowait = true, desc = "Refresh cache counts" })
  vim.keymap.set("n", control_keys.close, function()
    vim.api.nvim_buf_delete(buffer, { force = true })
  end, { buffer = buffer, nowait = true, desc = "Close cache counts" })
  refresh()
  return buffer
end

return M
