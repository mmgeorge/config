local client = require("forge.client")
local session = require("forge.session")

local M = {}

---@class ForgeProviderUsage
---@field plan string?
---@field session_usage ForgeSessionUsageAmount[]
---@field source "queried"|"observed"|"cached"
---@field observed_at integer?
---@field groups ForgeUsageGroup[]
---@field earned_resets ForgeEarnedResets?

---@class ForgeSessionUsageAmount
---@field amount string
---@field unit "credits"|"ai_credits"|"usd"|"premium_requests"
---@field estimated boolean
---@field observed_at integer?

---@class ForgeUsageGroup
---@field label string?
---@field active boolean
---@field windows ForgeUsageWindow[]

---@class ForgeUsageWindow
---@field id string
---@field label string
---@field duration_minutes integer?
---@field remaining_fraction number?
---@field balance ForgeUsageBalance?
---@field status "available"|"near_limit"|"exhausted"|"disabled"|"unlimited"?
---@field resets_at integer?
---@field reset_estimated boolean
---@field observed_at integer?
---@field additional_usage ForgeAdditionalUsage?

---@class ForgeUsageBalance
---@field remaining string?
---@field allowance string?
---@field used string?
---@field unit string

---@class ForgeAdditionalUsage
---@field allowed boolean?
---@field in_use boolean?
---@field balance ForgeUsageBalance?
---@field resets_at integer?

---@class ForgeEarnedResets
---@field available_count integer
---@field expiries (integer|userdata)[]?

---@class ForgeProviderUsageReading
---@field matches fun(): boolean
---@field value ForgeProviderUsage?

---@class ForgeProviderUsagePanel
---@field win integer
---@field close fun()

local session_unit = {
  credits = "credits",
  ai_credits = "AI credits",
  usd = "USD",
  premium_requests = "premium requests",
}

local status_label = {
  near_limit = "Near limit",
  exhausted = "Limit reached",
  disabled = "Disabled",
  unlimited = "Unlimited",
}

local short_window_labels = { ["5-hour"] = "5h", Weekly = "7d" }

local function duration(seconds)
  local minutes = math.floor(seconds / 60)
  if minutes < 1 then return "<1m" end
  if minutes < 60 then return minutes .. "m" end
  local hours = math.floor(minutes / 60)
  if hours < 24 then return ("%dh %dm"):format(hours, minutes % 60) end
  return ("%dd %dh"):format(math.floor(hours / 24), hours % 24)
end

local function reset_date(timestamp)
  return os.date("%b %d, %Y at %I:%M %p %Z", timestamp)
end

local function observation_age(timestamp, now)
  if not timestamp then return nil end
  local age = now - timestamp
  return age < 60 and "Observed just now" or ("Observed " .. duration(age) .. " ago")
end

---@param used string
---@param confirmed_ai_credits boolean
---@return string
local function copilot_used_equivalent(used, confirmed_ai_credits)
  if not confirmed_ai_credits then return "" end
  local cents, fraction = used:match("^(%d+)%.?(%d*)$")
  if not cents then return "" end
  cents = cents:gsub("^0+", "")
  if cents == "" and fraction:find("[1-9]") then return " (<$0.01)" end
  -- At one cent per credit, rounding to whole credits gives the displayed cents.
  if fraction:sub(1, 1) >= "5" then
    local prefix, nines = cents:match("^(.-)(9*)$")
    local digit = (tonumber(prefix:sub(-1)) or 0) + 1
    cents = prefix:sub(1, -2) .. digit .. nines:gsub("9", "0")
  end
  cents = string.rep("0", math.max(0, 3 - #cents)) .. cents
  return " (~$" .. cents:sub(1, -3) .. "." .. cents:sub(-2) .. ")"
end

local function amount_text(amount, unit)
  return unit == "USD" and ("$" .. amount .. " USD") or (amount .. " " .. unit)
end

---@param balance ForgeUsageBalance
---@param copilot boolean
---@return string[]
local function balance_fields(balance, copilot)
  local fields = {}
  if balance.used then
    local used = balance.allowance and (balance.used .. " of " .. balance.allowance) or balance.used
    if balance.unit == "USD" and balance.allowance then used = balance.used .. " of $" .. balance.allowance end
    fields[#fields + 1] = amount_text(used, balance.unit) .. " used"
      .. copilot_used_equivalent(balance.used, copilot and balance.unit == "AI credits")
  elseif balance.allowance then
    fields[#fields + 1] = amount_text(balance.allowance, balance.unit) .. " included"
  end
  if balance.remaining then
    fields[#fields + 1] = (balance.used and balance.allowance and balance.remaining
      or amount_text(balance.remaining, balance.unit)) .. " left"
  end
  return fields
end

---@param window ForgeUsageWindow
local function blocked(window)
  return window.status == "exhausted" or window.status == "disabled"
end

---@param group ForgeUsageGroup
---@return ForgeUsageWindow[]
local function ordered_windows(group)
  local windows = {}
  for _, window in ipairs(group.windows) do
    if blocked(window) then windows[#windows + 1] = window end
  end
  for _, window in ipairs(group.windows) do
    if not blocked(window) then windows[#windows + 1] = window end
  end
  return windows
end

local function reset_text(timestamp, estimated, now)
  if not timestamp then return "Reset time unavailable" end
  local date = reset_date(timestamp)
  if estimated then date = date .. " (estimated)" end
  if timestamp <= now then return "Awaiting refresh · Reset " .. date end
  return "Resets in " .. duration(timestamp - now) .. " · " .. date
end

---@param rows string[]
---@param window ForgeUsageWindow
local function append_window(rows, window, copilot, observed_at, now)
  local fields = { window.label }
  local fraction = window.remaining_fraction
  if fraction then
    local cells = math.floor(fraction * 10 + 0.5)
    fields[#fields + 1] = ("%s%s  %.0f%% left"):format(string.rep("█", cells), string.rep("░", 10 - cells), fraction * 100)
  elseif window.status ~= "unlimited" then
    fields[#fields + 1] = "Percentage unavailable"
  end
  fields[#fields + 1] = status_label[window.status]
  if window.resets_at or window.status ~= "unlimited" then
    fields[#fields + 1] = reset_text(window.resets_at, window.reset_estimated, now)
  end
  if window.observed_at and window.observed_at ~= observed_at then
    fields[#fields + 1] = observation_age(window.observed_at, now)
  end
  rows[#rows + 1] = table.concat(fields, " · ")
  if window.balance then
    local balance = balance_fields(window.balance, copilot)
    if #balance > 0 then rows[#rows + 1] = "  " .. table.concat(balance, " · ") end
  end
  local additional = window.additional_usage
  if additional then
    local extra = additional.balance and balance_fields(additional.balance, copilot) or {}
    if additional.in_use then extra[#extra + 1] = "Active"
    elseif additional.allowed ~= nil then extra[#extra + 1] = additional.allowed and "Allowed" or "Disabled" end
    if additional.resets_at then extra[#extra + 1] = reset_text(additional.resets_at, false, now) end
    if #extra > 0 then rows[#rows + 1] = "  Additional usage   " .. table.concat(extra, " · ") end
  end
end

---@param reading ForgeProviderUsage?
---@param provider string
---@param now integer
---@return string[]
local function format_rows(reading, provider, now)
  local rows = { "", "This session   Usage unavailable", "", "Account limits" }
  if not reading then
    rows[#rows + 1] = "Usage unavailable for this provider session"
    return rows
  end
  local copilot = provider == "copilot"
  local amounts = {}
  for _, amount in ipairs(reading.session_usage) do
    local text = amount_text(amount.amount, session_unit[amount.unit]) .. " used"
      .. copilot_used_equivalent(amount.amount, copilot and amount.unit == "ai_credits")
    if amount.estimated then text = text .. " · Provider estimate" end
    if reading.source == "observed" and amount.observed_at then
      text = text .. " · " .. observation_age(amount.observed_at, now)
    end
    amounts[#amounts + 1] = text
  end
  if #amounts > 0 then rows[2] = "This session   " .. table.concat(amounts, " · ") end
  if reading.source ~= "queried" then
    local age = observation_age(reading.observed_at, now)
    rows[#rows + 1] = reading.source == "cached" and ("Cached reading" .. (age and " · " .. age or ""))
      or age or "Latest provider observation"
  end
  local has_windows = false
  for _, group in ipairs(reading.groups) do
    if #group.windows > 0 then
      has_windows = true
      if group.label or group.active then
        rows[#rows + 1] = (group.label or "Model quota") .. (group.active and " · Active model" or "")
      end
      for _, window in ipairs(ordered_windows(group)) do
        append_window(rows, window, copilot, reading.observed_at, now)
      end
    end
  end
  if not has_windows then rows[#rows + 1] = "Quota data unavailable" end
  local resets = reading.earned_resets
  if resets then
    rows[#rows + 1] = ""
    rows[#rows + 1] = "Earned resets available   " .. resets.available_count
    local expiry_count = {}
    for _, expiry in ipairs(resets.expiries or {}) do
      if type(expiry) == "number" then
        local date = os.date("%Y-%m-%d", expiry)
        if type(date) == "string" then
          local entry = expiry_count[date] or { timestamp = expiry, count = 0 }
          entry.count = entry.count + 1
          expiry_count[date] = entry
        end
      end
    end
    local known_count = 0
    local dates = vim.tbl_keys(expiry_count)
    table.sort(dates)
    for _, date in ipairs(dates) do
      local expiry = expiry_count[date]
      local count = expiry.count
      known_count = known_count + count
      rows[#rows + 1] = ("  %d %s %s"):format(
        count, count == 1 and "expires" or "expire", os.date("%b %d, %Y", expiry.timestamp))
    end
    if known_count > 0 and known_count < resets.available_count then
      rows[#rows + 1] = ("  %d with expiry unavailable"):format(resets.available_count - known_count)
    end
  end
  return rows
end

---@param state ForgeHarnessPresentationState
---@return ForgeProviderUsageReading?
local function current_reading(state)
  local reading = state.provider_usage
  if reading and reading.matches() then return reading end
  state.provider_usage = nil
end

---@param state ForgeHarnessPresentationState
---@return { text: string, group: string }[]
function M.winbar(state)
  local reading = current_reading(state)
  local report = reading and reading.value
  if not report then return {} end
  local now = os.time()
  local summary = {}
  local has_active_group = false
  for _, group in ipairs(report.groups) do
    has_active_group = has_active_group or group.active
  end
  for _, group in ipairs(report.groups) do
    if group.active or not group.label or not has_active_group then
      for _, window in ipairs(ordered_windows(group)) do
        local label = short_window_labels[window.label] or window.label
        if group.label and #report.groups > 1 and not has_active_group then
          label = group.label .. " " .. label
        end
        local reset = window.resets_at
        if not reset or reset > now then
          if blocked(window) then
            summary[#summary + 1] = label .. " " .. status_label[window.status]
              .. (reset and (" " .. duration(reset - now)) or "")
          elseif window.remaining_fraction then
            summary[#summary + 1] = ("%s %.0f%%"):format(label, window.remaining_fraction * 100)
          end
        end
      end
    end
  end
  if report.earned_resets and report.earned_resets.available_count > 0 then
    local count = report.earned_resets.available_count
    summary[#summary + 1] = ("%d %s available"):format(count, count == 1 and "reset" or "resets")
  end
  if #summary == 0 then return {} end
  return { { text = table.concat(summary, " · "), group = "ForgeStatusHint" } }
end

---@param state ForgeHarnessPresentationState
---@param refresh_winbar fun()
function M.open(state, refresh_winbar)
  local target = state.session
  if not target then return end
  local id, provider, epoch = target.id, target.provider, state.runtime_epoch
  local generation = client.host_get_generation()
  local function matches()
    return state.session ~= nil and state.session.id == id and state.session.provider == provider
      and state.runtime_epoch == epoch and client.host_get_generation() == generation
      and not state.switching_provider and not state.initial_snapshot_pending and not state.host_error
  end

  local previous = state.provider_usage_panel
  if previous then previous.close() end
  local origin = vim.api.nvim_get_current_win()
  local function selected()
    return session.selected_harness() == state
  end

  local buf = vim.api.nvim_create_buf(false, true)
  vim.bo[buf].bufhidden = "wipe"
  local width = math.max(1, math.floor(vim.o.columns * 0.85))
  local height = math.max(1, math.floor(vim.o.lines * 0.65))
  vim.cmd.stopinsert()
  local win = vim.api.nvim_open_win(buf, true, {
    relative = "editor", width = width, height = height, style = "minimal", border = "rounded",
    row = math.floor((vim.o.lines - height) / 2), col = math.floor((vim.o.columns - width) / 2),
  })
  vim.wo[win].wrap = true
  vim.wo[win].linebreak = true
  local timer = assert(vim.uv.new_timer())
  ---@type ForgeProviderUsagePanel
  local panel
  local function close()
    if state.provider_usage_panel ~= panel then return end
    state.provider_usage_panel = nil
    timer:stop()
    timer:close()
    local restore = selected() and vim.api.nvim_get_current_win() == win
    if vim.api.nvim_win_is_valid(win) then vim.api.nvim_win_close(win, true) end
    if restore and vim.api.nvim_win_is_valid(origin) then vim.api.nvim_set_current_win(origin) end
  end
  panel = { win = win, close = close }
  state.provider_usage_panel = panel
  vim.keymap.set("n", "<Esc>", close, { buffer = buf, nowait = true, desc = "Close provider usage" })
  vim.api.nvim_create_autocmd("WinClosed", { pattern = tostring(win), once = true, callback = function()
    if state.provider_usage_panel == panel then
      state.provider_usage_panel = nil
      timer:stop()
      timer:close()
    end
  end })

  local reading = current_reading(state)
  local status = "Refreshing usage…"
  local rendered
  local function redraw()
    local report = reading and reading.value
    local rows = not report and status == "Refreshing usage…" and { "", "", status }
      or format_rows(report, provider, os.time())
    local provider_name = target.provider_label or ({
      codex = "Codex", claude = "Claude Code", copilot = "GitHub Copilot", antigravity = "Antigravity",
    })[provider] or provider or "Provider"
    rows[1] = provider_name .. " usage" .. (report and report.plan and (" · " .. report.plan) or "")
    if status and rows[3] ~= status then table.insert(rows, 3, status) end
    if vim.deep_equal(rows, rendered) then return end
    rendered = rows
    vim.api.nvim_win_call(win, function()
      local view = vim.fn.winsaveview()
      vim.bo[buf].modifiable = true
      vim.api.nvim_buf_set_lines(buf, 0, -1, false, rows)
      vim.bo[buf].modifiable = false
      vim.fn.winrestview(view)
    end)
  end
  if not matches() then status = nil end
  redraw()
  if not matches() then return end
  timer:start(1000, 1000, vim.schedule_wrap(function()
    if state.provider_usage_panel ~= panel then return end
    if not matches() or not selected() then
      close()
    else
      redraw()
    end
    refresh_winbar()
  end))
  client.request({ session_id = id, method = "session.provider.usage.get" }, function(result, failure)
    if not matches() or not selected() or state.provider_usage_panel ~= panel then return end
    if failure then
      status = (reading and reading.value and "Stale reading · " or "") .. "Refresh failed · " .. failure:gsub("%s+", " ")
    else
      reading = { matches = matches, value = result }
      state.provider_usage = reading
      status = nil
    end
    redraw()
    refresh_winbar()
  end)
end

return M
