local markers = require("forge.views.picker.markers")
local popup = require("forge.infra.popup_window")
local M = {}

---@param name string
---@param labels string
---@return string
function M.resolve_type(name, labels)
  if name ~= "" then
    return ({ feature = "feat", feat = "feat", bug = "bug" })[name:lower()] or ""
  end
  local lower = labels:lower()
  if lower:find("feat", 1, true) then return "feat" end
  return lower:find("bug", 1, true) and "bug" or ""
end

---@alias GithubIssueRules table<string,table<string,boolean>>
---@param lines string[]
---@return GithubIssueRules?, string?
function M.parse(lines)
  local rules = {}
  for index, line in ipairs(lines) do
    line = vim.trim(line):lower()
    if line ~= "" then
      local field, value = line:match("^(%a+):%s*(.+)$")
      if value then value = value:match('^"([^"]+)"$') or value:match('^[^"]+$') end
      if not value or not (field == "milestone" or field == "assignee"
        or (field == "type" and (value == "feat" or value == "bug"))
        or (field == "project" and value:match("^[^/%s]+/%d+$"))) then
        return nil, "Invalid issue filter on line " .. index .. ": " .. line
      end
      rules[field] = rules[field] or {}
      rules[field][value] = true
    end
  end
  return rules
end

---@param rules GithubIssueRules
---@param fields GithubIssueFields
---@param resolved string
---@return boolean
function M.matches(rules, fields, resolved)
  if not next(rules) or (rules.type and rules.type[resolved])
    or (rules.milestone and rules.milestone[fields.milestone:lower()]) then return true end
  for _, user in ipairs(fields.assignees) do
    if rules.assignee and rules.assignee[user:lower()] then return true end
  end
  for _, project in ipairs(fields.projects) do
    if rules.project and rules.project[project:lower()] then return true end
  end
  return false
end

---@param host string
---@param refresh fun()
function M.new(host, refresh)
  local path = markers.path("github-issue-filters", host)
  local lines = vim.fn.filereadable(path) == 1 and vim.fn.readfile(path) or {}
  local rules, failure = M.parse(lines)
  if failure then vim.notify(failure, vim.log.levels.ERROR) end
  local enabled = vim.fn.filereadable(path .. ".disabled") == 0
  local function active()
    return enabled and rules ~= nil and next(rules) ~= nil
  end
  local function edit()
    local buffer, window = popup.open({
      relative = "editor", width = math.floor(vim.o.columns * 0.4), height = math.max(1, math.floor(vim.o.lines * 0.25)),
      title = "Issue filters: one per line (OR)", filetype = "GithubIssueFilters", zindex = 95,
    })
    vim.api.nvim_buf_set_lines(buffer, 0, -1, false, lines)
    local previous, saved = enabled, rules
    local function draft()
      return vim.api.nvim_buf_get_lines(buffer, 0, -1, false)
    end
    vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI", "TextChangedP" }, {
      buffer = buffer, callback = function()
        local parsed = M.parse(draft())
        if not parsed then return end
        enabled, rules = true, parsed
        refresh()
      end,
    })
    vim.api.nvim_create_autocmd("WinClosed", {
      pattern = tostring(window), once = true, callback = function()
        enabled, rules = previous, saved
        vim.schedule(refresh)
      end,
    })
    local function close()
      vim.cmd.stopinsert()
      popup.close(window)
    end
    local function save()
      local values = draft()
      local parsed, reason = M.parse(values)
      if not parsed then return vim.notify(reason, vim.log.levels.ERROR) end
      local temporary = path .. "." .. vim.uv.hrtime()
      local ok, err = pcall(function()
        vim.fn.mkdir(vim.fs.dirname(path), "p")
        assert(vim.fn.writefile(values, temporary) == 0, "Cannot write " .. temporary)
        assert(vim.uv.fs_rename(temporary, path))
      end)
      if not ok then
        vim.fn.delete(temporary)
        return vim.notify(tostring(err), vim.log.levels.ERROR)
      end
      lines, saved = values, parsed
      if markers.set(path, "disabled", false) then previous = true end
      close()
    end
    local keys = require("forge.shared.keymaps").view_keys_for("form", "save")
    for _, key in ipairs(keys) do
      vim.keymap.set({ "n", "i" }, key, save, { buffer = buffer, desc = "Save issue filters" })
    end
    if keys[1] then vim.api.nvim_win_set_config(window, { footer = " " .. keys[1] .. " save " }) end
    vim.keymap.set("n", "q", close, { buffer = buffer })
    vim.keymap.set({ "n", "i" }, "<C-c>", close, { buffer = buffer })
    if #lines == 0 then vim.cmd.startinsert() end
  end
  return {
    header = function()
      if active() then return "Filters: On", "ForgePickerSelected" end
      return "Filters: Off", "ForgePickerHint"
    end,
    rules = function() return enabled and rules or {} end,
    actions = {
      { command = "edit_prefixes", desc = "Edit issue filters", callback = edit, show_hint = true, pin_hint = true },
      { command = "toggle_prefixes", desc = "Toggle issue filters", show_hint = true, callback = function()
        if not rules or not next(rules) then return edit() end
        if markers.set(path, "disabled", enabled) then
          enabled = not enabled
          refresh()
        end
      end },
    },
  }
end

return M
