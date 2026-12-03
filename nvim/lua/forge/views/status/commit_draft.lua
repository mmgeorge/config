local M = {}

---Open an editor-local draft without acquiring a Git write reservation.
---@param win integer
---@param workspace string
---@param merge? {subject?: string, message_path?: string}
---@param submit fun(message: string)
function M.open(win, workspace, merge, submit)
  local previous, bar = vim.api.nvim_win_get_buf(win), vim.wo[win].winbar
  local lines = { "" }
  if merge and merge.message_path then
    local metadata, failure, code = vim.uv.fs_lstat(merge.message_path)
    if metadata then
      if metadata.type ~= "file" then error("MERGE_MSG is not a regular file") end
      lines = vim.fn.readfile(merge.message_path)
    elseif code ~= "ENOENT" then error(failure) end
  end
  local buf = vim.api.nvim_create_buf(false, true)
  vim.api.nvim_buf_set_name(buf, "forge://commit/" .. buf .. "/COMMIT_EDITMSG")
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, lines)
  vim.b[buf].forge_commit_buffer = true
  vim.b[buf].ai_commit_generated = not merge
  vim.bo[buf].bufhidden = "wipe"
  vim.bo[buf].filetype = "gitcommit"
  local ai = require("forge.integrations.ai_commit")
  local finished = false
  local function finish(send)
    if finished then return end
    finished = true
    require("forge.text").invalidate(buf)
    ai.cancel_buffer_generation(buf)
    local message = send and table.concat(vim.api.nvim_buf_get_lines(buf, 0, -1, false), "\n")
    if vim.api.nvim_win_is_valid(win) and vim.api.nvim_buf_is_valid(previous) then
      vim.wo[win].winbar = bar
      vim.api.nvim_win_set_buf(win, previous)
    end
    if message then submit(message) end
  end
  local map = { buffer = buf, silent = true, nowait = true }
  vim.keymap.set({ "n", "i" }, "<C-c><C-c>", function() vim.cmd("stopinsert") finish(true) end, map)
  vim.keymap.set({ "n", "i" }, "<C-q>", function() vim.cmd("stopinsert") finish(false) end, map)
  vim.keymap.set("n", "q", function() finish(false) end, map)
  vim.keymap.set({ "n", "i" }, "<C-a>", function()
    ai.populate_commit_buffer_when_ready(buf, workspace, true)
  end, map)
  vim.api.nvim_create_autocmd("BufWipeout", { buffer = buf, once = true, callback = function()
    if not finished then
      finished = true
      ai.cancel_buffer_generation(buf)
      if vim.api.nvim_win_is_valid(win) then vim.wo[win].winbar = bar end
    end
  end })
  vim.api.nvim_win_set_buf(win, buf)
  vim.wo[win].winbar = " %#Comment#<C-c><C-c>%* queue commit   %#Comment#<C-q>%* abort   %#Comment#<C-a>%* regenerate staged "
  if not merge then ai.populate_commit_buffer_when_ready(buf, workspace) end
end

return M
