local M = {}

--- Writes one row run, keeping a one-row replacement on the cheaper in-row path.
---@param buffer integer
---@param start_row integer
---@param finish integer
---@param text string[]
local function write_rows(buffer, start_row, finish, text)
  if finish - start_row == 1 and #text == 1 then
    local previous = vim.api.nvim_buf_get_lines(buffer, start_row, finish, true)[1]
    if previous == text[1] then return end
    vim.api.nvim_buf_set_text(buffer, start_row, 0, start_row, #previous, text)
  else
    vim.api.nvim_buf_set_lines(buffer, start_row, finish, true, text)
  end
end

--- Applies descending edits while retaining untouched text and extmarks.
--- Exact patches write each edit range directly. Set `diff` for whole-buffer replacements
--- (such as editable-region restores) that must skip unchanged rows to preserve marks.
---@param buffer integer
---@param edits {start_row: integer, removed_rows: integer, text: string[], append_column: integer?}[]
---@param empty? boolean Whether the old document consists only of Neovim's placeholder line.
---@param diff? boolean Whether multi-row edits should diff against existing buffer lines.
function M.apply(buffer, edits, empty, diff)
  for _, edit in ipairs(edits) do
    local finish = empty and 1 or edit.start_row + edit.removed_rows
    if edit.append_column then
      vim.api.nvim_buf_set_text(buffer, edit.start_row, edit.append_column, edit.start_row, edit.append_column, edit.text)
    elseif not diff or empty or edit.removed_rows < 2 or #edit.text < 2 then
      write_rows(buffer, edit.start_row, finish, edit.text)
    else
      local previous = vim.api.nvim_buf_get_lines(buffer, edit.start_row, finish, true)
      local hunk_list = vim.text.diff(table.concat(previous, "\n") .. "\n", table.concat(edit.text, "\n") .. "\n",
        { result_type = "indices" })
      ---@cast hunk_list integer[][]
      for index = #hunk_list, 1, -1 do
        local hunk = hunk_list[index]
        local removed_first, removed_count, inserted_first, inserted_count = hunk[1], hunk[2], hunk[3], hunk[4]
        -- An insertion names the row it follows; a replacement or deletion names its first row.
        local first = edit.start_row + (removed_count == 0 and removed_first or removed_first - 1)
        local text = {}
        for row = inserted_first, inserted_first + inserted_count - 1 do text[#text + 1] = edit.text[row] end
        write_rows(buffer, first, first + removed_count, text)
      end
    end
  end
end

return M
