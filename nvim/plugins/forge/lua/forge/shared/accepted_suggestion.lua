local control_keys = require("forge.shared.keymaps").controls
local M = {}
local namespace = vim.api.nvim_create_namespace("ForgeAcceptedSuggestion")
local delete_suggestion = "<Plug>(ForgeDeleteAcceptedCompletion)"
local insert_delete_keys = vim.keycode("<C-g>u" .. delete_suggestion .. "<C-g>u")
local backspace = vim.keycode(control_keys.backspace)

---@alias ForgeSuggestionTextEdit { newText: string, range: { start: { line: integer, character: integer } } }

---@param buffer integer
---@param normal boolean
local function suggestion_at_cursor(buffer, normal)
  if not vim.bo[buffer].modifiable then return end
  local cursor = vim.api.nvim_win_get_cursor(0)
  local row, column = cursor[1] - 1, cursor[2]
  if normal then
    local line = vim.api.nvim_get_current_line()
    local after_character = vim.fn.byteidx(line, vim.fn.charidx(line, column) + 1)
    if after_character <= column then return end
    column = after_character
  end
  if row == 0 and column == 0 then return end
  local previous = column > 0 and { row, column - 1 } or { row - 1, 0 }
  local marks = vim.api.nvim_buf_get_extmarks(buffer, namespace, previous, { row, column },
    { details = true, overlap = true })
  for _, mark in ipairs(marks) do
    local first_row, first_column, details = mark[2], mark[3], mark[4]
    if not details.invalid and details.end_row == row and details.end_col == column
      and (first_row < row or first_column < column) then
      local line = vim.api.nvim_buf_get_lines(buffer, first_row, first_row + 1, true)[1]
      local trigger = line:sub(first_column + 1, first_column + 1)
      if trigger == "@" or trigger == "#" then return mark end
    end
  end
end

local function remove_suggestion(buffer, normal)
  local mark = suggestion_at_cursor(buffer, normal)
  if not mark then return false end
  local first_row, first_column, details = mark[2], mark[3], mark[4]
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_buf_set_text(buffer, first_row, first_column, details.end_row, details.end_col, {})
  vim.api.nvim_win_set_cursor(window, { first_row + 1, first_column })
  return true
end

---Delete the accepted suggestion ending under the Normal-mode cursor.
---@return boolean
function M.delete_at_cursor()
  return remove_suggestion(vim.api.nvim_get_current_buf(), true)
end

---@param buffer integer
---@param allowed? fun(): boolean?
function M.attach(buffer, allowed)
  vim.b[buffer].forge_tracks_suggestions = true
  vim.keymap.set("i", delete_suggestion, function() remove_suggestion(buffer, false) end, { buffer = buffer })
  vim.keymap.set("i", control_keys.backspace, function()
    if allowed and not allowed() then return "" end
    return suggestion_at_cursor(buffer, false) and insert_delete_keys or backspace
  end, { buffer = buffer, expr = true, replace_keycodes = false, desc = "Delete an accepted suggestion or Backspace" })
end

---Track the byte range installed by the suggestion's text edit.
---@param buffer integer
---@param edit ForgeSuggestionTextEdit
function M.mark(buffer, edit)
  if not vim.b[buffer].forge_tracks_suggestions then return end
  local first = edit.range.start
  local lines = vim.split(edit.newText, "\n", { plain = true })
  vim.api.nvim_buf_set_extmark(buffer, namespace, first.line, first.character, {
    end_row = first.line + #lines - 1,
    end_col = #lines[#lines] + (#lines == 1 and first.character or 0),
    right_gravity = true,
    end_right_gravity = false,
    invalidate = true,
  })
end

return M
