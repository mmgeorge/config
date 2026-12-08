local client = require("forge.client")
local picker = require("forge.views.picker")
local session = require("forge.session")

local M = {}

---@class ForgeProviderUsage
---@field plan string?
---@field session_usage ForgeSessionUsageAmount[]
---@field source "queried"|"observed"|"cached"
---@field observed_at integer?
---@field groups ForgeUsageGroup[]
---@field earned_resets ForgeEarnedResets?

---@class ForgeTokenAmount
---@field count string?
---@field partial boolean

---@class ForgeSessionTokenReport
---@field total ForgeTokenAmount[]
---@field main ForgeTokenAmount[]
---@field subagents ForgeTokenAmount[]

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
---@field close fun()

local next_owner = 0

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

local function calendar_date(timestamp, now)
  local format = os.date("%Y", timestamp) == os.date("%Y", now) and "%b %d" or "%b %d, %Y"
  return (tostring(os.date(format, timestamp)):gsub(" 0(%d)", " %1", 1))
end

local function reset_date(timestamp, now)
  local time = tostring(os.date("%I:%M %p", timestamp)):gsub("^0", "")
  local zone = tostring(os.date("%Z", timestamp))
  local region, season = zone:match("^(%a+) (%a+) Time$")
  if (region == "Pacific" or region == "Mountain" or region == "Central" or region == "Eastern")
    and (season == "Standard" or season == "Daylight") then
    zone = region:sub(1, 1) .. season:sub(1, 1) .. "T"
  end
  return calendar_date(timestamp, now) .. " at " .. time .. (zone ~= "" and (" " .. zone) or "")
end

local function observation_age(timestamp, now)
  if not timestamp then return nil end
  local age = now - timestamp
  return age < 60 and "Observed just now" or ("Observed " .. duration(age) .. " ago")
end

---@param used string
---@param confirmed_ai_credits boolean
---@return string
local function rounded_decimal(amount, places)
  local whole, fraction = amount:match("^(%d+)%.?(%d*)$")
  if not whole then return amount end
  local digits = whole .. (fraction .. string.rep("0", places)):sub(1, places)
  if fraction:sub(places + 1, places + 1) >= "5" then
    local prefix, nines = digits:match("^(.-)(9*)$")
    local digit = (tonumber(prefix:sub(-1)) or 0) + 1
    digits = prefix:sub(1, -2) .. digit .. nines:gsub("9", "0")
  end
  if places == 0 then return digits end
  return digits:sub(1, -places - 1) .. "." .. digits:sub(-places)
end

local function copilot_used_equivalent(used, confirmed_ai_credits)
  if not confirmed_ai_credits then return "" end
  local whole, fraction = used:match("^(%d+)%.?(%d*)$")
  if not whole then return "" end
  if not whole:find("[1-9]") and fraction:find("[1-9]") then return " (<$0.01)" end
  local cents = rounded_decimal(used, 0):gsub("^0+", "")
  cents = string.rep("0", math.max(0, 3 - #cents)) .. cents
  return " (~$" .. cents:sub(1, -3) .. "." .. cents:sub(-2) .. ")"
end

local function display_amount(amount, unit)
  if unit == "AI credits" or unit == "credits" then return rounded_decimal(amount, 2) end
  return amount
end

local function amount_text(amount, unit)
  amount = display_amount(amount, unit)
  return unit == "USD" and ("$" .. amount .. " USD") or (amount .. " " .. unit)
end

---@param balance ForgeUsageBalance
---@param copilot boolean
---@return string[]
local function balance_fields(balance, copilot)
  local fields = {}
  if balance.used then
    local used = balance.allowance
      and (display_amount(balance.used, balance.unit) .. " of " .. display_amount(balance.allowance, balance.unit))
      or balance.used
    if balance.unit == "USD" and balance.allowance then used = balance.used .. " of $" .. balance.allowance end
    fields[#fields + 1] = amount_text(used, balance.unit) .. " used"
      .. copilot_used_equivalent(balance.used, copilot and balance.unit == "AI credits")
  elseif balance.allowance then
    fields[#fields + 1] = amount_text(balance.allowance, balance.unit) .. " included"
  end
  if balance.remaining then
    fields[#fields + 1] = (balance.used and balance.allowance and balance.remaining
      and display_amount(balance.remaining, balance.unit)
      or amount_text(balance.remaining, balance.unit)) .. " left"
  end
  return fields
end

---@param window ForgeUsageWindow
local function blocked(window)
  return window.status == "exhausted" or window.status == "disabled"
end

local function is_credit_balance(provider, window)
  return provider == "codex" and window.id == "credits"
end

---@param group ForgeUsageGroup
---@return ForgeUsageWindow[]
local function ordered_windows(group, provider)
  local windows = {}
  for _, window in ipairs(group.windows) do
    if blocked(window) and not is_credit_balance(provider, window) then windows[#windows + 1] = window end
  end
  for _, window in ipairs(group.windows) do
    if not blocked(window) and not is_credit_balance(provider, window) then windows[#windows + 1] = window end
  end
  return windows
end

local function reset_fields(timestamp, estimated, now)
  if not timestamp then return "Reset time unavailable" end
  local date = reset_date(timestamp, now)
  if estimated then date = date .. " (estimated)" end
  if timestamp <= now then return "Awaiting refresh", "Reset " .. date end
  return "Resets in " .. duration(timestamp - now), date
end

local function row(label, value, reset, section)
  return { label = label, columns = { label, value or "", reset or "" }, section = section }
end

local function notice(label, section)
  return { label = label, columns = {}, wrap_label = true, section = section }
end

local function reported_spend(balance)
  return balance and balance.used and balance.used:find("[1-9]") ~= nil
end

---@param rows table[]
---@param window ForgeUsageWindow
local function append_window(rows, window, copilot, observed_at, now, section)
  if window.status == "unlimited" then
    local balance = window.balance
    local value = "Unlimited"
    if balance and reported_spend(balance) then value = value .. " · " .. balance_fields(balance, copilot)[1] end
    rows[#rows + 1] = row(window.label, value, nil, section)
    if window.observed_at and window.observed_at ~= observed_at then
      rows[#rows + 1] = row("", observation_age(window.observed_at, now))
    end
    local additional = window.additional_usage and window.additional_usage.balance
    if additional and reported_spend(additional) then
      rows[#rows + 1] = row("Additional usage", balance_fields(additional, copilot)[1])
    end
    return
  end
  local remaining = ""
  local fraction = window.remaining_fraction
  if fraction then
    local cells = math.floor(fraction * 10 + 0.5)
    remaining = ("%s%s  %.0f%% left"):format(string.rep("█", cells), string.rep("░", 10 - cells), fraction * 100)
  else
    remaining = "Percentage unavailable"
  end
  local reset, date = reset_fields(window.resets_at, window.reset_estimated, now)
  local status = status_label[window.status]
  rows[#rows + 1] = row(window.label, remaining, reset, section)
  if date or status then rows[#rows + 1] = row("", status, date) end
  if window.observed_at and window.observed_at ~= observed_at then
    rows[#rows + 1] = row("", observation_age(window.observed_at, now))
  end
  for _, value in ipairs(window.balance and balance_fields(window.balance, copilot) or {}) do
    rows[#rows + 1] = row("", value)
  end

  local additional = window.additional_usage
  if not additional then return end
  local extra = additional.balance and balance_fields(additional.balance, copilot) or {}
  if additional.in_use then extra[#extra + 1] = "Active"
  elseif additional.allowed ~= nil then extra[#extra + 1] = additional.allowed and "Allowed" or "Disabled" end
  reset, date = nil, nil
  if additional.resets_at then reset, date = reset_fields(additional.resets_at, false, now) end
  if #extra > 0 or reset then
    rows[#rows + 1] = row("Additional usage", extra[1], reset)
    if date or extra[2] then rows[#rows + 1] = row("", extra[2], date) end
    for index = 3, #extra do rows[#rows + 1] = row("", extra[index]) end
  end
end

---@param rows table[]
---@param resets ForgeEarnedResets
local function append_earned_resets(rows, resets, now)
  rows[#rows + 1] = row("Earned resets", ("%d available"):format(resets.available_count), nil, "")
  local expiry_count = {}
  for _, expiry in ipairs(resets.expiries or {}) do
    if type(expiry) == "number" then
      local date = tostring(os.date("%Y-%m-%d", expiry))
      local entry = expiry_count[date] or { timestamp = expiry, count = 0 }
      entry.count = entry.count + 1
      expiry_count[date] = entry
    end
  end
  local known_count = 0
  local dates = vim.tbl_keys(expiry_count)
  table.sort(dates)
  for _, date in ipairs(dates) do
    local expiry = expiry_count[date]
    local count = expiry.count
    known_count = known_count + count
    rows[#rows + 1] = row("", ("%d %s %s"):format(
      count, count == 1 and "expires" or "expire", calendar_date(expiry.timestamp, now)))
  end
  if known_count > 0 and known_count < resets.available_count then
    rows[#rows + 1] = row("", ("%d with expiry unavailable"):format(resets.available_count - known_count))
  end
end

---@param amount ForgeTokenAmount
local function token_text(amount)
  if not amount.count then return "Unavailable" end
  local count = amount.count:reverse():gsub("(%d%d%d)", "%1,"):reverse():gsub("^,", "")
  return count .. (amount.partial and " (partial)" or "")
end

---@param spend ForgeSessionTokenReport?
---@param token_status string?
---@param reading ForgeProviderUsage?
---@param provider_status string?
---@param provider string
---@param now integer
---@return table[]
local function format_rows(spend, token_status, reading, provider_status, provider, now)
  local rows = {}
  if spend then
    rows[1] = row("Session tokens", "Input", "Output")
    rows[2] = row("Total", token_text(spend.total[1]), token_text(spend.total[2]))
    rows[3] = row("  Main agent", token_text(spend.main[1]), token_text(spend.main[2]))
    rows[4] = row("  Subagents", token_text(spend.subagents[1]), token_text(spend.subagents[2]))
  elseif token_status then
    rows[1] = notice(token_status, "Session tokens")
  end
  if provider_status then rows[#rows + 1] = notice(provider_status, #rows > 0 and "" or nil) end
  if not reading then
    if not provider_status then
      rows[#rows + 1] = notice("Usage unavailable for this provider session", "Account limits")
    end
    return rows
  end
  local copilot = provider == "copilot"
  local first = #rows + 1
  for index, amount in ipairs(reading.session_usage) do
    local text = amount_text(amount.amount, session_unit[amount.unit]) .. " used"
      .. copilot_used_equivalent(amount.amount, copilot and amount.unit == "ai_credits")
    if amount.estimated then text = text .. " · Provider estimate" end
    if reading.source == "observed" and amount.observed_at then
      text = text .. " · " .. observation_age(amount.observed_at, now)
    end
    rows[#rows + 1] = row(index == 1 and "Provider session" or "", text, nil, index == 1 and first > 1 and "" or nil)
  end
  if #rows < first then rows[first] = row("Provider session", "Usage unavailable", nil, first > 1 and "" or nil) end
  local section = "Account limits"
  if reading.source ~= "queried" then
    local age = observation_age(reading.observed_at, now)
    rows[#rows + 1] = notice(reading.source == "cached" and ("Cached reading" .. (age and " · " .. age or ""))
      or age or "Latest provider observation", section)
    section = nil
  end
  local has_windows = false
  for _, group in ipairs(reading.groups) do
    if #group.windows > 0 then
      has_windows = true
      if group.label then
        rows[#rows + 1] = notice(group.label .. (group.active and " · Active model" or ""), section)
        section = nil
      end
      for _, window in ipairs(ordered_windows(group, provider)) do
        append_window(rows, window, copilot, reading.observed_at, now, section)
        section = nil
      end
      for _, window in ipairs(group.windows) do
        if is_credit_balance(provider, window) then
          local balance = window.balance and window.balance.remaining
          local available = balance and (display_amount(balance, "credits") .. " left")
            or status_label[window.status] or (window.status == "available" and "Available") or "Balance unavailable"
          rows[#rows + 1] = row(window.label, available, nil, section)
          section = nil
        end
      end
    end
  end
  if not has_windows then rows[#rows + 1] = notice("Quota data unavailable", section) end
  local resets = reading.earned_resets
  if resets then append_earned_resets(rows, resets, now) end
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
      for _, window in ipairs(ordered_windows(group, state.session and state.session.provider)) do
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
---@param host table
---@param refresh_winbar fun()
function M.open(state, host, refresh_winbar)
  local target = state.session
  if not target then return end
  local id, provider, epoch = target.id, target.provider, state.runtime_epoch
  local generation = client.host_get_generation()
  local function matches()
    return state.session ~= nil and state.session.id == id and state.session.provider == provider
      and state.runtime_epoch == epoch and client.host_get_generation() == generation
      and not state.switching_provider and not state.initial_snapshot_pending and not state.host_error
  end

  next_owner = next_owner + 1
  local owner = "harness-usage:" .. next_owner
  local provider_name = target.provider_label or ({
    codex = "Codex", claude = "Claude Code", copilot = "GitHub Copilot", antigravity = "Antigravity",
  })[provider] or provider or "Provider"
  local panel = { close = function()
    if picker.is_open(owner) then picker.close() end
  end }
  local timer
  local function dispose()
    if state.provider_usage_panel == panel then state.provider_usage_panel = nil end
    if timer then timer:stop() timer:close() timer = nil end
  end

  local reading = current_reading(state)
  local loading = "Refreshing usage…"
  local status = matches() and loading or nil
  local spend
  local token_status = matches() and "Reading session tokens…" or nil
  local function contents()
    local report = reading and reading.value
    local subtitle = provider_name .. (report and report.plan and (" · " .. report.plan) or "")
    local rows = format_rows(spend, token_status, report, status, provider, os.time())
    return subtitle, rows
  end
  local function picker_spec(subtitle, rows)
    return {
      owner = owner,
      host = host,
      page_list = { {
        id = "usage", title = "Usage", subtitle = subtitle, option_list = rows,
        read_only = true, wrap_column = 2, flexible_column = 2,
      } },
      on_dispose = dispose,
    }
  end
  local subtitle, rendered = contents()
  picker.open(picker_spec(subtitle, rendered))
  state.provider_usage_panel = panel
  if not matches() then return end
  local function redraw()
    local title, rows = contents()
    if title == subtitle and vim.deep_equal(rows, rendered) then return end
    subtitle, rendered = title, rows
    picker.update(picker_spec(subtitle, rendered))
  end
  local function current()
    return matches() and session.selected_harness() == state and picker.is_open(owner)
  end
  timer = assert(vim.uv.new_timer())
  timer:start(1000, 1000, vim.schedule_wrap(function()
    if state.provider_usage_panel ~= panel then return end
    if not current() then
      panel.close()
      dispose()
    else
      redraw()
    end
    refresh_winbar()
  end))
  client.request({ session_id = id, method = "session.provider.usage.get" }, function(result, failure)
    if not current() then return end
    if failure then
      status = (reading and reading.value and "Stale reading · " or "") .. "Refresh failed · " .. failure:gsub("%s+", " ")
    else
      reading = { matches = matches, value = type(result) == "table" and result or nil }
      state.provider_usage = reading
      status = nil
    end
    redraw()
    refresh_winbar()
  end)
  client.request({ session_id = id, method = "session.usage.tokens.get" }, function(result, failure)
    if not current() then return end
    if failure then
      token_status = "Token usage unavailable · " .. failure:gsub("%s+", " ")
    else
      spend = result
      token_status = nil
    end
    redraw()
  end)
end

return M
