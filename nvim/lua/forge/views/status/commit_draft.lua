local M = {}
local footer_namespace = vim.api.nvim_create_namespace("forge.commit_draft.footer")
local section_heading = {
  staged = "# Changes to be committed:",
  unstaged = "# Changes not staged for commit:",
}

---@param files ForgeStatusFileRecord[]
---@return string[]
local function status_footer(files)
  local sections = { staged = {}, unstaged = {} }
  for _, file in ipairs(files) do
    local section = sections[file.untracked and "unstaged" or file.section]
    if section then
      local change = file.untracked and "untracked" or (file.change == "added" and "new file" or file.change)
      local path = file.path
      if (change == "renamed" or change == "copied") and type(file.origin) == "string" then
        path = file.origin .. " -> " .. path
      end
      section[#section + 1] = ("#\t%-12s%s"):format(change .. ":", path)
    end
  end
  local footer = {}
  for _, name in ipairs({ "staged", "unstaged" }) do
    if #sections[name] > 0 then
      if #footer > 0 then footer[#footer + 1] = "#" end
      footer[#footer + 1] = section_heading[name]
      vim.list_extend(footer, sections[name])
    end
  end
  return footer
end

---Open an editor-local draft without acquiring a Git write reservation.
---@param win integer
---@param workspace string
---@param merge? {subject?: string, message_path?: string}
---@param files ForgeStatusFileRecord[]
---@param submit fun(message: string)
function M.open(win, workspace, merge, files, submit)
  local previous, bar = vim.api.nvim_win_get_buf(win), vim.wo[win].winbar
  local lines = { "" }
  if merge and merge.message_path then
    local metadata, failure, code = vim.uv.fs_lstat(merge.message_path)
    if metadata then
      if metadata.type ~= "file" then error("MERGE_MSG is not a regular file") end
      lines = vim.fn.readfile(merge.message_path)
    elseif code ~= "ENOENT" then error(failure) end
  end
  local footer = status_footer(files)
  if #footer > 0 and merge then lines[#lines + 1] = "" end
  local message_end = #lines
  local buf = vim.api.nvim_create_buf(false, true)
  vim.api.nvim_buf_set_name(buf, "forge://commit/" .. buf .. "/COMMIT_EDITMSG")
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, vim.list_extend(lines, footer))
  local footer_mark
  if #footer > 0 then
    footer_mark = vim.api.nvim_buf_set_extmark(buf, footer_namespace, message_end, 0, { right_gravity = true })
  end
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
    local message
    if send then
      local last = footer_mark and vim.api.nvim_buf_get_extmark_by_id(buf, footer_namespace, footer_mark, {})[1] or -1
      local draft = vim.api.nvim_buf_get_lines(buf, 0, last, false)
      if footer_mark and draft[#draft] == "" then draft[#draft] = nil end
      message = table.concat(draft, "\n")
    end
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
