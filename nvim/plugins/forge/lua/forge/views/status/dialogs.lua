local control_keys = require("forge.shared.keymaps").controls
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
  vim.keymap.set({ "i", "n" }, control_keys.confirm, function()
    vim.cmd("stopinsert")
    if vim.api.nvim_buf_line_count(buffer) ~= 1 then
      require("forge.infra.notifications").error("A branch name must fit on one line")
      return
    end
    finish(vim.api.nvim_buf_get_lines(buffer, 0, -1, false)[1] or "")
  end, { buffer = buffer, desc = "Confirm" })
  vim.keymap.set("i", control_keys.cancel, function() finish(nil) end, { buffer = buffer, desc = "Cancel" })
  for _, key in ipairs(control_keys.dismiss) do
    vim.keymap.set("n", key, function() finish(nil) end, { buffer = buffer, nowait = true, desc = "Cancel" })
  end
  vim.api.nvim_create_autocmd("BufLeave", { buffer = buffer, once = true, callback = function() finish(nil) end })
  return buffer
end

---@param replica ForgeStatusReplica
---@param location table
---@return boolean
local function is_changed_line(replica, location)
  local entry, row = replica.source_entry[location.block], location.position.row
  if not entry or entry.hunk_header and entry.hunk_header[row] or entry.hunk_gap and entry.hunk_gap[row] then return false end
  local before, after = require("forge.shared.diff_selection").coordinates(entry.metadata, row)
  -- A combined modification and a hidden rename have both sides on one row.
  return (before ~= nil) ~= (after ~= nil) or entry.metadata.replacement_target ~= nil
    or entry.metadata.diff_question_anchor ~= nil
end

---@param count integer
---@param noun string
---@return string
local function counted(count, noun)
  return ("%d %s%s"):format(count, noun, count == 1 and "" or "s")
end

---Describe selected lines, plus any whole files selected by their headings.
---@param replica ForgeStatusReplica
---@param target table[] Changed lines and file headings.
---@return string[]
local function discard_lines_message(replica, target)
  local count, paths = 0, { body = {}, file = {} }
  for _, location in ipairs(target) do
    local model = replica.file[location.id or location.file]
    paths[location.kind][model.display_path or model.record.path] = true
    if location.kind == "body" then count = count + 1 end
  end
  local names = vim.tbl_keys(paths.body)
  local prompt = ("Discard %s in %s"):format(counted(count, "selected line"),
    #names == 1 and names[1] or counted(#names, "file"))
  local whole = vim.tbl_count(paths.file)
  if whole > 0 then prompt = prompt .. " and ALL changes to " .. counted(whole, "file") end
  return { prompt .. "?" }
end

---@param replica ForgeStatusReplica
---@param captured ForgeStatusInput
---@param selection? {target: table[]}
---@return string[]? message Nil when the target has no change to discard.
function M.discard_message(replica, captured, selection)
  local target = { captured.location }
  if selection then
    target = vim.tbl_filter(function(location)
      return location.kind ~= "body" or is_changed_line(replica, location)
    end, selection.target)
    if vim.iter(target):any(function(location) return location.kind == "body" end) then
      return discard_lines_message(replica, target)
    end
  end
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

---@param replica ForgeStatusReplica
---@param captured ForgeStatusInput
---@param selection? {target: table[]}
---@return string[]? message
---@return table<string, boolean>? files Repository-relative names, independent of display cwd.
function M.restore_index_message(replica, captured, selection)
  local paths, files, count = {}, {}, 0
  for _, location in ipairs(selection and selection.target or { captured.location }) do
    local model = replica.file[location.kind == "file" and location.id or location.file]
    if not model then return end
    if selection then
      if location.kind ~= "body" then return end
      if is_changed_line(replica, location) then count = count + 1 end
    end
    paths[model.display_path or model.record.path] = true
    files[model.record.path] = true
  end
  local scope = captured.location.kind == "file" and "the entire file" or "this hunk"
  if selection then
    if count == 0 then return end
    scope = count == 1 and "this line" or ("%d lines"):format(count)
  end
  local message = { ("Discard %s from the working file only?"):format(scope) }
  for _, path in ipairs(vim.fn.sort(vim.tbl_keys(paths))) do message[#message + 1] = "  " .. path end
  return message, files
end

---@param root string
---@param files table<string, boolean>
---@return string? failure
function M.unsaved_discard_error(root, files)
  local function identity(path)
    local name = vim.fs.normalize(vim.fn.resolve(path), { expand_env = false })
    return vim.fn.has("win32") == 1 and name:lower() or name
  end
  local modified = {}
  for _, buffer in ipairs(vim.api.nvim_list_bufs()) do
    if vim.api.nvim_buf_is_loaded(buffer) and vim.bo[buffer].modified then
      local name = vim.api.nvim_buf_get_name(buffer)
      if name ~= "" then modified[identity(name)] = true end
    end
  end
  for path in pairs(files) do
    if modified[identity(vim.fs.joinpath(root, path))] then
      return ("Can't discard changes: %s has unsaved edits."):format(path)
    end
  end
end

return M
