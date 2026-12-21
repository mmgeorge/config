local control_keys = require("forge.shared.keymaps").controls
local markers = require("forge.views.picker.markers")
local notifications = require("forge.infra.notifications")
local popup = require("forge.infra.popup_window")
local keymap_setup = require("forge.shared.keymap_setup")

local M = {}

local function prefixes(lines)
  local result, seen = {}, {}
  for _, line in ipairs(lines) do
    local value = vim.trim(line)
    if value ~= "" and not seen[value] then
      result[#result + 1] = value
      seen[value] = true
    end
  end
  return result
end

---@param root string
---@param refresh fun()
function M.load(root, refresh)
  root = vim.fs.normalize(vim.uv.fs_realpath(root) or root, { expand_env = false })
  if vim.fn.has("win32") == 1 then root = vim.fn.tolower(root) end
  local path = markers.path("branch-filters", root)
  local values = {}
  if vim.fn.filereadable(path) == 1 then
    local ok, lines = pcall(vim.fn.readfile, path)
    if not ok then notifications.error(tostring(lines), "ForgeStatus") return end
    values = prefixes(lines)
  end
  local enabled = vim.fn.filereadable(path .. ".disabled") == 0
  local function edit()
    local buffer, window = popup.open({
      relative = "editor", width = math.floor(vim.o.columns * 0.4), height = math.max(1, math.floor(vim.o.lines * 0.25)),
      title = "Branch filters: one prefix per line", filetype = "ForgeBranchFilters", zindex = 95,
    })
    vim.api.nvim_buf_set_lines(buffer, 0, -1, false, values)
    local saved = values
    local previous = enabled
    enabled = true
    if not previous then refresh() end
    vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI", "TextChangedP" }, {
      buffer = buffer,
      callback = function()
        local draft = prefixes(vim.api.nvim_buf_get_lines(buffer, 0, -1, false))
        if vim.deep_equal(values, draft) then return end
        values = draft
        refresh()
      end,
    })
    vim.api.nvim_create_autocmd("WinClosed", {
      pattern = tostring(window), once = true,
      callback = function()
        enabled = previous
        if values ~= saved or not previous then
          values = saved
          vim.schedule(refresh)
        end
      end,
    })
    local function close()
      vim.cmd.stopinsert()
      popup.close(window)
    end
    local function save()
      local next_values = prefixes(vim.api.nvim_buf_get_lines(buffer, 0, -1, false))
      local temporary = path .. "." .. vim.uv.hrtime()
      local ok, failure = pcall(function()
        vim.fn.mkdir(vim.fs.dirname(path), "p")
        assert(vim.fn.writefile(next_values, temporary) == 0, "Cannot write " .. temporary)
        assert(vim.uv.fs_rename(temporary, path))
      end)
      if not ok then
        vim.fn.delete(temporary)
        notifications.error(tostring(failure), "ForgeStatus")
        return
      end
      values, saved = next_values, next_values
      close()
      if previous then refresh() end
    end
    local keys = keymap_setup.view_keys_for("form", "save")
    for _, key in ipairs(keys) do
      vim.keymap.set({ "n", "i" }, key, save, { buffer = buffer, desc = "Save branch filters" })
    end
    if keys[1] then vim.api.nvim_win_set_config(window, { footer = " " .. keys[1] .. " save " }) end
    vim.keymap.set("n", control_keys.close, close, { buffer = buffer, desc = "Close" })
    vim.keymap.set({ "n", "i" }, control_keys.cancel, close, { buffer = buffer, desc = "Cancel" })
    if #values == 0 then vim.cmd.startinsert() end
  end
  return {
    matches = function(name, pinned)
      if pinned or not enabled or #values == 0 then return true end
      for _, prefix in ipairs(values) do
        if vim.startswith(name, prefix) then return true end
      end
      return false
    end,
    header = function()
      if enabled and #values > 0 then return "Filters: On", "ForgePickerSelected" end
      return "Filters: Off", "ForgePickerHint"
    end,
    actions = {
        { command = "edit_prefixes", callback = edit, show_hint = true, pin_hint = true },
        { command = "toggle_prefixes", show_hint = true, callback = function()
          if #values > 0 and markers.set(path, "disabled", enabled) then
            enabled = not enabled
            refresh()
          end
        end },
    },
  }
end

return M
