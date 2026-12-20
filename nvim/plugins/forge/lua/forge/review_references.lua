local M = {}

local namespace = vim.api.nvim_create_namespace("ForgeReviewReferences")
local buffers = {}
local editable = require("forge.editable")
local document = require("forge.buffer")

local function field_at(replica, row, first, last)
  if replica.editable.native then
    return editable.guard_region(replica.editable, { row = row, column = first }, { row = row, column = last })
  end
  local location = document.locate(replica, row, first)
  local block = location and replica.block[location.block]
  if block then return document.target_at(block.metadata.editable_region or {}, location.position) end
end

local function visit(replica, row, callback)
  local line = vim.api.nvim_buf_get_lines(replica.buffer, row, row + 1, false)[1]
  if not line then return end
  for start, digits, finish in line:gmatch("()#(%d+)()") do
    local before, after = line:sub(start - 1, start - 1), line:sub(finish, finish)
    local number = tonumber(digits)
    if number and number > 0 and number <= 9007199254740991
      and not before:match("[%w_./#@%-]") and not after:match("[%w_/#]") then
      local field = field_at(replica, row, start - 1, finish - 1)
      if field and field ~= "reviewers" and callback(number, start - 1, finish - 1) then return number end
    end
  end
end

---Get the GitHub reference at a zero-based buffer position.
---@param replica table
---@param row integer
---@param column integer
---@return integer?
function M.at(replica, row, column)
  return visit(replica, row, function(_, first, last) return column >= first and column < last end)
end

local function annotate(buffer, cursor, row, owner)
  visit(owner.state.replica, row, function(number, first, last)
    if cursor[1] == row + 1 and cursor[2] >= first and cursor[2] <= last then return end
    local title = owner.title(number)
    if type(title) == "string" and title ~= "" then
      vim.api.nvim_buf_set_extmark(buffer, namespace, row, last, {
        virt_text_pos = "inline",
        virt_text = { { " (" .. title:gsub("%c", " ") .. ")", "Comment" } },
      })
    end
  end)
end

---Refresh the title annotations for the visible rows of a PR buffer.
---@param buffer integer
function M.refresh(buffer)
  local owner = buffers[buffer]
  if not owner or owner.pending then return end
  owner.pending = true
  vim.schedule(function()
    owner.pending = nil
    local native = owner.state.replica.editable.native
    if buffers[buffer] ~= owner or native and native.applying then return end
    vim.api.nvim_buf_clear_namespace(buffer, namespace, 0, -1)
    local active = vim.api.nvim_get_current_win()
    local cursor = vim.api.nvim_win_get_buf(active) == buffer and vim.api.nvim_win_get_cursor(active) or { 0, 0 }
    local visited = {}
    for _, window in ipairs(vim.fn.win_findbuf(buffer)) do
      local view = vim.fn.getwininfo(window)[1]
      for row = view.topline - 1, view.botline - 1 do
        if not visited[row] then
          visited[row] = true
          annotate(buffer, cursor, row, owner)
        end
      end
    end
  end)
end

---Show cached reference titles beside their source tokens in a PR field.
---@param state table
---@param title fun(number: integer): string?
function M.attach(state, title)
  local buffer = state.replica.buffer
  if buffers[buffer] then M.refresh(buffer) return end
  buffers[buffer] = { state = state, title = title }
  vim.api.nvim_create_autocmd({ "BufWinEnter", "CursorMoved", "CursorMovedI", "TextChanged", "TextChangedI", "WinEnter", "WinLeave" }, {
    buffer = buffer,
    callback = function() M.refresh(buffer) end,
  })
  local scroll = vim.api.nvim_create_autocmd("WinScrolled", {
    callback = function()
      for _, window in ipairs(vim.fn.win_findbuf(buffer)) do
        if vim.v.event[tostring(window)] then M.refresh(buffer) return end
      end
    end,
  })
  vim.api.nvim_create_autocmd("BufWipeout", {
    buffer = buffer, once = true,
    callback = function()
      buffers[buffer] = nil
      vim.api.nvim_del_autocmd(scroll)
    end,
  })
  M.refresh(buffer)
end

return M
