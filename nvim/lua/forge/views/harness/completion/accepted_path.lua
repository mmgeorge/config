local M = {}
local namespace = vim.api.nvim_create_namespace("ForgeHarnessAcceptedPath")
local delete_path = "<Plug>(ForgeHarnessDeleteAcceptedPath)"
local insert_delete_keys = vim.keycode("<C-g>u" .. delete_path .. "<C-g>u")
local backspace = vim.keycode("<BS>")

---@param buffer integer
---@param normal boolean
local function path_at_cursor(buffer, normal)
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
      if line:sub(first_column + 1, first_column + 1) == "@" then return mark end
    end
  end
end

local function remove_path(buffer, normal)
  local mark = path_at_cursor(buffer, normal)
  if not mark then return end
  local first_row, first_column, details = mark[2], mark[3], mark[4]
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_buf_set_text(buffer, first_row, first_column, details.end_row, details.end_col, {})
  vim.api.nvim_win_set_cursor(window, { first_row + 1, first_column })
end

local function attach_normal_delete(buffer)
  local effective = { x = { rhs = "x", expr = 0, noremap = 1 } }
  for _, mappings in ipairs({ vim.api.nvim_get_keymap("n"), vim.api.nvim_buf_get_keymap(buffer, "n") }) do
    for _, mapping in ipairs(mappings) do
      effective[mapping.lhs] = mapping
    end
  end

  local current_x = effective.x
  local direct_x = current_x.rhs == "x" and current_x.expr == 0 and current_x.noremap == 1
  for key, mapping in pairs(effective) do
    if mapping.rhs == "x" and mapping.expr == 0 and (mapping.noremap == 1 or direct_x) then
      vim.keymap.set("n", key, function()
        return path_at_cursor(buffer, true) and delete_path or "x"
      end, { buffer = buffer, expr = true, nowait = mapping.nowait == 1, silent = mapping.silent == 1,
        desc = "Delete an accepted @ path or the character under the cursor" })
    end
  end
  vim.keymap.set("n", delete_path, function() remove_path(buffer, true) end, { buffer = buffer })
end

---@param buffer integer
function M.attach(buffer)
  vim.keymap.set("i", delete_path, function() remove_path(buffer, false) end, { buffer = buffer })
  vim.keymap.set("i", "<BS>", function()
    return path_at_cursor(buffer, false) and insert_delete_keys or backspace
  end, { buffer = buffer, expr = true, replace_keycodes = false, desc = "Delete an accepted @ path or Backspace" })
  attach_normal_delete(buffer)
end

---Track the byte range installed by the completion's text edit.
---@param buffer integer
---@param edit lsp.TextEdit
function M.mark(buffer, edit)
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
