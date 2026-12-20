local M = {}
local gh = require("github.gh")
local popup = require("forge.infra.popup_window")
local api = vim.api
local namespace = api.nvim_create_namespace("GithubAuth")
local required = { "repo", "read:org", "read:project" }
local permissions = table.concat(required, ", ")
local keys = { action = "<CR>", check = "r", close = "q", cancel = "<Esc>" }

local function highlight_icons()
  local palette = require("theme.palette")
  api.nvim_set_hl(0, "GithubAuthReady", { fg = palette.green })
  api.nvim_set_hl(0, "GithubAuthMissing", { fg = palette.yellow })
  api.nvim_set_hl(0, "GithubAuthFailed", { fg = palette.red })
end

local function fail(message)
  vim.notify(message, vim.log.levels.ERROR, { title = "GitHub Authentication" })
end

local function valid_host(host)
  return host:match("^[%w][%w.-]*$") and not host:find("%.%.") and not host:find("[.-]$")
    and not host:find(".-", 1, true) and not host:find("-.", 1, true)
end

---@param entry GithubAuthEntry
local function missing_permissions(entry)
  local granted = {}
  for scope in (entry.scopes or ""):gmatch("[^,%s']+") do granted[scope] = true end
  granted["read:org"] = granted["read:org"] or granted["admin:org"] or granted["write:org"]
  granted["read:project"] = granted["read:project"] or granted.project
  return vim.tbl_filter(function(scope) return not granted[scope] end, required)
end

---@param host string
---@param entry GithubAuthEntry
local function host_row(host, entry)
  local missing = missing_permissions(entry)
  local icon, color, action, detail = "✓", "GithubAuthReady", "Refresh permissions", "Granted: " .. permissions
  if entry.state ~= "success" then
    icon, color, action = "✗", "GithubAuthFailed", "Sign in"
    detail = "Not authenticated. Required: " .. permissions
    missing = required
  elseif #missing > 0 then
    icon, color = "!", "GithubAuthMissing"
    detail = (entry.scopes and "Missing: " or "Cannot verify: ") .. table.concat(missing, ", ")
  end
  local source = entry.tokenSource or ""
  local override = source:match("^GITHUB_.*TOKEN$") or source:match("^GH_.*TOKEN$")
  if override then action = "Open token settings" end
  return {
    host = host, icon = icon, color = color, action = action, detail = detail,
    label = host .. "   " .. (entry.login ~= "" and entry.login or "Not authenticated"),
    override = override, login = entry.state ~= "success", scopes = #missing > 0 and missing or required,
  }
end

---@param command string[]
---@param done fun()
local function authorize(command, done)
  local buffer, window = popup.open({
    title = "GitHub Authorization", width = math.min(84, vim.o.columns - 4),
    height = math.min(16, vim.o.lines - 4), zindex = 90,
  })
  local ok, job = pcall(vim.fn.jobstart, command, {
    term = true,
    on_exit = vim.schedule_wrap(function(_, code)
      if code == 0 then
        if api.nvim_win_is_valid(window) then popup.close(window, api.nvim_get_current_win() == window) end
      else
        fail("gh auth " .. command[3] .. " exited with code " .. code .. ". See the authorization terminal.")
      end
      done()
    end),
  })
  if not ok or job <= 0 then
    popup.close(window)
    fail("Could not start GitHub CLI: " .. tostring(job))
    done()
    return
  end
  vim.bo[buffer].bufhidden = "wipe"
  vim.cmd.startinsert()
end

function M.open()
  if vim.fn.executable("gh") ~= 1 then return fail("GitHub CLI (gh) is not installed") end
  highlight_icons()
  local width = math.min(72, vim.o.columns - 4)
  local buffer, window = popup.open({
    title = "GitHub Authentication", filetype = "GithubAuth", cursorline = true, width = width, height = 4,
  })
  vim.bo[buffer].modifiable = false
  local rows = {}
  local busy = false
  local function selected()
    return rows[math.min(api.nvim_win_get_cursor(window)[1], #rows)]
  end

  local function details()
    local row = selected()
    if not row then return end
    if api.nvim_win_get_cursor(window)[1] > #rows then api.nvim_win_set_cursor(window, { #rows, 0 }) end
    local hint = row.override and (row.override .. " overrides gh. Update or remove it.") or ""
    if #rows + 3 <= api.nvim_win_get_height(window) then
      vim.bo[buffer].modifiable = true
      api.nvim_buf_set_lines(buffer, #rows, -1, false, { "", "  " .. row.detail, "  " .. hint })
      vim.bo[buffer].modifiable = false
    else
      api.nvim_win_set_config(window, { title = " " .. row.detail .. " " })
    end
    local footer = (" %s %s   %s Recheck   %s Close "):format(keys.action, row.action, keys.check, keys.close)
    api.nvim_win_set_config(window, { footer = footer })
  end

  local function check(preferred)
    if busy or not api.nvim_win_is_valid(window) then return end
    busy = true
    gh.auth_status_async(function(hosts, failure)
      busy = false
      if not api.nvim_win_is_valid(window) then return end
      if not hosts then
        if #rows == 0 then popup.close(window, api.nvim_get_current_win() == window) end
        return fail(failure)
      end
      local current = selected()
      local target = preferred or (current and current.host) or require("github.repo_cache").hostname()
      local index = 1
      rows = {}
      local names = vim.tbl_keys(hosts)
      table.sort(names)
      for _, host in ipairs(names) do
        rows[#rows + 1] = host_row(host, hosts[host])
        if host == target then index = #rows end
      end
      rows[#rows + 1] = {
        icon = "+", color = "Special", label = "Add host", action = "Add host", detail = "Required: " .. permissions,
      }
      if current and not current.host and not preferred then index = #rows end
      local lines = {}
      for i, row in ipairs(rows) do lines[i] = "  " .. row.icon .. "  " .. row.label end
      local height = math.min(#rows + 3, vim.o.lines - 4)
      local top, left = popup.center(nil, width, height)
      api.nvim_win_set_config(window, { relative = "editor", row = top, col = left, height = height,
        title = " GitHub Authentication " })
      vim.bo[buffer].modifiable = true
      api.nvim_buf_set_lines(buffer, 0, -1, false, lines)
      api.nvim_buf_clear_namespace(buffer, namespace, 0, -1)
      for i, row in ipairs(rows) do
        api.nvim_buf_set_extmark(buffer, namespace, i - 1, 2, { end_col = 2 + #row.icon, hl_group = row.color })
      end
      api.nvim_win_set_cursor(window, { index, 0 })
      details()
    end)
  end

  local function run(host, row)
    if not api.nvim_win_is_valid(window) then return end
    if not valid_host(host) then return fail("Enter a hostname without a scheme, port or path") end
    if row.override then
      if not gh.open_url("https://" .. host .. "/settings/tokens") then return fail("Could not open token settings") end
      return
    end
    local login = not row.host or row.login
    local command = { "gh", "auth", login and "login" or "refresh", "--hostname", host,
      "--scopes", table.concat(row.scopes or required, ",") }
    if login then vim.list_extend(command, { "--web", "--git-protocol", "ssh" }) end
    busy = true
    authorize(command, function()
      busy = false
      check(host)
    end)
  end

  local function activate()
    local row = selected()
    if busy or not row then return end
    if row.host then return run(row.host, row) end
    local function submit(values)
      if not api.nvim_win_is_valid(window) then return end
      local host = vim.trim(values[1]):lower()
      if host == "" then return end
      for i, existing in ipairs(rows) do
        if existing.host == host then
          api.nvim_win_set_cursor(window, { i, 0 })
          details()
          return
        end
      end
      run(host, row)
    end
    require("forge.shared.input_picker").open({
      title = "GitHub hostname", subtype = "text", pin_scope = "github-host", selected = {},
      position = { row = api.nvim_win_get_cursor(window)[1] - 1, column = 2, width = 44 },
      apply = submit,
    })
  end

  local function map(key, callback, description)
    vim.keymap.set("n", key, callback, { buffer = buffer, silent = true, nowait = true, desc = description })
  end
  local function close() popup.close(window) end
  map(keys.close, close, "Close authentication")
  map(keys.cancel, close, "Close authentication")
  map(keys.action, activate, "Manage host permissions")
  map(keys.check, check, "Recheck hosts")
  api.nvim_create_autocmd("CursorMoved", { buffer = buffer, callback = details })
  vim.defer_fn(function()
    if api.nvim_win_is_valid(window) and #rows == 0 then
      api.nvim_win_set_config(window, { title = " Checking GitHub authentication… " })
    end
  end, 120)
  check()
end

return M
