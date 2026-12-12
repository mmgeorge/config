local M = {}

local letters = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"

---@class CursorPickerItem
---@field label string
---@field source? string

---Reserve initials before assigning spare letters to duplicates. The popup owns q.
---@param rows CursorPickerItem[]
---@return string[]
local function shortcuts(rows)
  local used = { q = true }
  local keys = {}
  for index, row in ipairs(rows) do
    local initial = row.label:match("^[a-zA-Z]")
    if initial and not used[initial:lower()] then
      keys[index] = initial:lower()
      used[keys[index]] = true
    end
  end
  local available = letters:gmatch(".")
  for index = 1, #rows do
    if not keys[index] then
      local key = available()
      while used[key] do key = available() end
      keys[index] = key
    end
  end
  return keys
end

---Return false when the full list needs a scrolling picker.
---@param title string
---@param rows CursorPickerItem[]
---@param on_choice fun(index?: integer)
---@return boolean
function M.open(title, rows, on_choice)
  if #rows == 0 or #rows >= #letters or #rows + 5 > vim.o.lines - vim.o.cmdheight then return false end
  local keys = shortcuts(rows)
  local options = {}
  for index, row in ipairs(rows) do
    local label = row.label:gsub("\r?\n", "\\n")
    if row.source then label = label .. "  [" .. row.source .. "]" end
    if vim.fn.strdisplaywidth(label) + 11 > vim.o.columns then return false end
    options[index] = { key = keys[index], label = label, value = index }
  end

  require("forge.infra.choice_popup").open({
    title = title,
    options = options,
    on_choice = on_choice,
    relative = "cursor",
    min_width = vim.fn.strdisplaywidth(title) + 2,
  })
  vim.fn.matchadd("Special", [=[^\s*\[\zs[a-zA-Z]\ze\]]=])
  vim.fn.matchadd("Comment", [=[  \zs\[[^]]\+\]$]=])
  return true
end

---@param fallback fun(items: any[], options: vim.ui.select.Opts?, on_choice: function)
function M.setup(fallback)
  -- Neovim routes all interactive code actions through this UI extension point.
  ---@diagnostic disable-next-line: duplicate-set-field
  vim.ui.select = function(items, options, on_choice)
    if not options or options.kind ~= "codeaction" then
      return fallback(items, options, on_choice)
    end

    local rows = {}
    for index, item in ipairs(items) do
      local client = vim.lsp.get_client_by_id(item.ctx.client_id)
      rows[index] = {
        label = item.action.title .. (item.action.disabled and " (disabled)" or ""),
        source = client and client.name,
      }
    end
    local function choose(index)
      on_choice(items[index], index)
    end
    if not M.open("Code actions", rows, choose) then
      return fallback(items, options, on_choice)
    end
  end
end

return M
