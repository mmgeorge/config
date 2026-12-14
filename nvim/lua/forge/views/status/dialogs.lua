local M = {}
local popup_window = require("forge.infra.popup_window")

---@param prefix string
---@param on_submit fun(name: string?)
---@param worktree_root? string Show the inferred checkout below the branch name.
---@return integer buffer
function M.branch_name(prefix, on_submit, worktree_root)
  local width = math.min(60, math.max(30, math.floor(vim.o.columns * 0.4)))
  if worktree_root then width = math.max(1, math.floor(vim.o.columns * 0.8)) end
  local buffer, window = popup_window.open({ relative = "editor", width = width, height = 1,
    title = worktree_root and "New worktree branch" or "New branch", filetype = "ForgeBranchPrompt" })
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { prefix })
  if worktree_root then
    local function preview()
      local name = vim.trim(vim.api.nvim_buf_get_lines(buffer, 0, 1, false)[1])
      local path = vim.fs.joinpath(worktree_root, name)
      vim.api.nvim_win_set_config(window, { footer = " " .. vim.fn.strtrans(path) .. " ", footer_pos = "left" })
    end
    preview()
    vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI", "TextChangedP" }, { buffer = buffer, callback = preview })
    vim.cmd("startinsert!")
  end
  local finished = false
  local function finish(value)
    if finished then return end
    finished = true
    popup_window.close(window)
    on_submit(value)
  end
  vim.keymap.set({ "i", "n" }, "<CR>", function()
    vim.cmd("stopinsert")
    if vim.api.nvim_buf_line_count(buffer) ~= 1 then
      require("forge.infra.notifications").error("A branch name must fit on one line")
      return
    end
    finish(vim.api.nvim_buf_get_lines(buffer, 0, -1, false)[1] or "")
  end, { buffer = buffer })
  vim.keymap.set("i", "<C-c>", function() finish(nil) end, { buffer = buffer })
  for _, key in ipairs({ "<Esc>", "q" }) do
    vim.keymap.set("n", key, function() finish(nil) end, { buffer = buffer, nowait = true })
  end
  vim.api.nvim_create_autocmd("BufLeave", { buffer = buffer, once = true, callback = function() finish(nil) end })
  return buffer
end

---@param replica ForgeStatusReplica
---@param captured ForgeStatusInput
---@param selection? {target: table[]}
---@return string[]?
function M.discard_message(replica, captured, selection)
  local target = selection and selection.target or { captured.location }
  local selected, path = {}, {}
  local function add(record, kind, display_path)
    if not record then return end
    selected[#selected + 1] = { record = record, kind = kind, display_path = display_path or record.path }
    path[record.path] = true
  end
  for _, location in ipairs(target) do
    if location.kind == "section" then
      local group = require("forge.status_inventory").groups(replica)[location.section]
      for i = 0, group and group.count - 1 or -1 do
        local model = replica.file[replica.root:at(group.first + i).entry.file]
        add(model.record, "file", model.display_path)
      end
    else
      local model = replica.file[location.id or location.file]
      add(model and model.record, location.kind, model and model.display_path)
    end
  end
  if #selected == 0 then return nil end
  if #selected == 1 then
    local item = selected[1]
    local prompt = item.kind == "body" and "Discard this hunk?"
      or item.record.untracked and "Delete untracked file?" or "Discard ALL changes to file?"
    return { prompt, "  " .. item.display_path }
  end
  return { ("Discard changes in %d file(s)?"):format(vim.tbl_count(path)) }
end

return M
