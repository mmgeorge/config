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

---@param amount string
---@param places integer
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

---@param amount number
---@return string
local function credit_count(amount)
  local count = ("%.2f"):format(amount / 1000)
  return amount > 0 and count == "0.00" and "<0.01" or count
end

local function display_amount(amount, unit)
  local credits = unit == "AI credits" and tonumber(amount)
  return credits and (credit_count(credits) .. "k") or amount
end

local function amount_text(amount, unit)
  if unit == "USD" then return "$" .. amount .. " USD" end
  return amount .. " " .. (unit == "AI credits" and "credits" or unit)
end

---@param balance ForgeUsageBalance
---@return string[]
local function balance_fields(balance)
  local fields = {}
  local unit = balance.unit
  if balance.used then
    local used = display_amount(balance.used, unit)
    if balance.allowance then
      used = used .. " of " .. (unit == "USD" and "$" or "") .. display_amount(balance.allowance, unit)
    end
    fields[#fields + 1] = amount_text(used, unit) .. " used"
  elseif balance.allowance then
    fields[#fields + 1] = amount_text(display_amount(balance.allowance, unit), unit) .. " included"
  end
  if balance.remaining then
    local remaining = display_amount(balance.remaining, unit)
    fields[#fields + 1] = (balance.used and balance.allowance and remaining or amount_text(remaining, unit)) .. " left"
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
  if not timestamp then return nil, nil end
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
  local unlimited = window.status == "unlimited"
  if copilot and unlimited then
    local balance = window.balance
    local value = "Unlimited"
    if balance and reported_spend(balance) then value = value .. " · " .. balance_fields(balance)[1] end
    rows[#rows + 1] = row(window.label, value, nil, section)
    if window.observed_at and window.observed_at ~= observed_at then
      rows[#rows + 1] = row("", observation_age(window.observed_at, now))
    end
    local additional = window.additional_usage and window.additional_usage.balance
    if additional and reported_spend(additional) then
      rows[#rows + 1] = row("Additional usage", balance_fields(additional)[1])
    end
    return
  end
  local remaining = ""
  local fraction = window.remaining_fraction
  if fraction then
    local cells = math.floor(fraction * 10 + 0.5)
    remaining = ("%s%s  %.0f%% left"):format(string.rep("█", cells), string.rep("░", 10 - cells), fraction * 100)
  end
  local reset, date = reset_fields(window.resets_at, window.reset_estimated, now)
  local status = status_label[window.status]
  if remaining == "" then remaining, status = status or "", nil end
  rows[#rows + 1] = row(window.label, remaining, reset, section)
  if date or status then rows[#rows + 1] = row("", status, date) end
  if window.observed_at and window.observed_at ~= observed_at then
    rows[#rows + 1] = row("", observation_age(window.observed_at, now))
  end
  for _, value in ipairs(window.balance and balance_fields(window.balance) or {}) do
    rows[#rows + 1] = row("", value)
  end

  local additional = window.additional_usage
  if not additional then return end
  local extra = additional.balance and balance_fields(additional.balance) or {}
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
    rows[#rows + 1] = row("", ("%d without a reported expiry"):format(resets.available_count - known_count))
  end
end

---@param amount ForgeTokenAmount
local function token_text(amount)
  if not amount.count then return "" end
  local whole = amount.count:sub(1, -4)
  local fraction = ("000" .. amount.count):sub(-3)
  local thousands = rounded_decimal((whole == "" and "0" or whole) .. "." .. fraction, 0)
  return (thousands:reverse():gsub("(%d%d%d)", "%1,"):reverse():gsub("^,", ""))
end

---@class ForgeCreditSubtotal
---@field amount number?
---@field complete boolean

---@class ForgeUsageBreakdownRow
---@field name string
---@field tokens ForgeTokenAmount[]
---@field credits ForgeCreditSubtotal
---@field cache_writes ForgeTokenAmount

---@class ForgeUsageBreakdown
---@field total ForgeUsageBreakdownRow
---@field main ForgeUsageBreakdownRow
---@field subagents ForgeUsageBreakdownRow
---@field rows ForgeUsageBreakdownRow[]
---@field notices string[]
---@field token_credits number[]?

---@param credit ForgeCreditSubtotal?
local function credit_text(credit)
  if not credit or type(credit.amount) ~= "number" then return "" end
  return credit_count(credit.amount)
end

local function columns(...)
  local values = { ... }
  return { label = values[1], columns = values }
end

local function with_billing(report, billing)
  if not report or not billing then return report end
  local function apply_credits(row, invoice)
    if not invoice then return row end
    return vim.tbl_extend("force", row, { credits = invoice.credits, cache_writes = invoice.cache_writes })
  end
  local invoice_by_name, saved_names, rows = {}, {}, {}
  for _, invoice in ipairs(billing.rows) do
    -- Ambiguous display labels cannot establish which model the credits belong to.
    invoice_by_name[invoice.name] = invoice_by_name[invoice.name] == nil and invoice or false
  end
  for _, row in ipairs(report.rows) do
    saved_names[row.name] = (saved_names[row.name] or 0) + 1
  end
  for _, row in ipairs(report.rows) do
    rows[#rows + 1] = apply_credits(row, saved_names[row.name] == 1 and invoice_by_name[row.name])
  end
  for _, invoice in ipairs(billing.rows) do
    if not saved_names[invoice.name] and invoice_by_name[invoice.name] then
      rows[#rows + 1] = apply_credits({
        name = invoice.name,
        tokens = { { partial = true }, { partial = true } },
      }, invoice)
    end
  end
  return {
    total = apply_credits(report.total, billing.total),
    main = apply_credits(report.main, billing.main),
    subagents = apply_credits(report.subagents, billing.subagents),
    rows = rows,
    token_credits = billing.token_credits,
    notices = vim.list_extend(vim.list_slice(report.notices), billing.notices),
  }
end

---@param view "model"|"profile"|"token_type"
---@param report ForgeUsageBreakdown?
---@param failure string?
---@param copilot boolean
local function breakdown_rows(view, report, failure, copilot)
  if not report then return { notice(failure or "Loading usage breakdown…") } end
  local rows = {}
  local credit_total = report.total.credits
  local function share(credits)
    if credit_total.complete and type(credit_total.amount) == "number" and credit_total.amount > 0
      and credits.complete and type(credits.amount) == "number" then
      return ("%.1f%%"):format(100 * credits.amount / credit_total.amount)
    end
    return ""
  end
  if view == "token_type" then
    local input, cached = report.total.tokens[5], report.total.tokens[6]
    local denominator, hits = tonumber(input.count), tonumber(cached.count)
    if denominator and hits and denominator > 0 and hits <= denominator then
      local filled = math.floor(20 * hits / denominator + 0.5)
      rows[1] = notice(("%.2f%%  %s%s  Cache hit rate (%s / %s)"):format(
        100 * hits / denominator, string.rep("█", filled), string.rep("░", 20 - filled),
        token_text(cached), token_text(input)))
    end
    local split = copilot and report.token_credits or nil
    local function category_credit(index)
      if not copilot then return nil, nil end
      if type(split) ~= "table" or not index then return "", "" end
      local credit = { amount = split[index], complete = credit_total.complete }
      return credit_text(credit), share(credit)
    end
    rows[#rows + 1] = columns("Token type", "Total", "Main", "Subs",
      copilot and "Credits" or nil, copilot and "Share" or nil)
    rows[#rows].section = ""
    for _, category in ipairs({
      { "Input", 1, 1 }, { "  Cache reads", 3 }, { "  Cache writes", false },
      { "Output", 2, 2 }, { "  Reasoning", 4 },
    }) do
      local function amount(group)
        return token_text(category[2] and group.tokens[category[2]] or group.cache_writes)
      end
      local cost, percentage = category_credit(category[3])
      rows[#rows + 1] = columns(category[1], amount(report.total), amount(report.main), amount(report.subagents), cost, percentage)
    end
    if type(split) == "table" and (split[3] or 0) > 0 then
      local cost, percentage = category_credit(3)
      rows[#rows + 1] = columns("Unattributed", "", "", "", cost, percentage)
    end
    if copilot then
      rows[#rows + 1] = columns("Total credits", "", "", "", credit_text(credit_total), share(credit_total))
    end
  else
    rows[1] = columns(view == "profile" and "Profile" or "Model", "Input", "Output",
      copilot and "Credits" or nil, copilot and "Share" or nil)
    local function append(entry)
      rows[#rows + 1] = columns(entry.name, token_text(entry.tokens[1]), token_text(entry.tokens[2]),
        copilot and credit_text(entry.credits) or nil, copilot and share(entry.credits) or nil)
    end
    if view == "profile" then append(report.main) end
    for _, entry in ipairs(report.rows) do
      if view ~= "model" or entry.name ~= "Unattributed"
        or (entry.tokens[1].count or ""):find("[1-9]")
        or (entry.tokens[2].count or ""):find("[1-9]")
        or (copilot and (entry.credits.amount or 0) > 0) then
        append(entry)
      end
    end
    append(report.total)
  end
  for _, text in ipairs(report.notices) do rows[#rows + 1] = notice(text) end
  return rows
end

---@param rows table[]
---@param reading ForgeProviderUsage
---@param now integer
---@param breakdown ForgeUsageBreakdown?
local function append_provider_session(rows, reading, now, breakdown)
  local first = #rows + 1
  for _, amount in ipairs(reading.session_usage) do
    if not (breakdown and amount.unit == "ai_credits" and type(breakdown.main.credits.amount) == "number") then
      local unit = session_unit[amount.unit]
      local text = amount_text(display_amount(amount.amount, unit), unit) .. " used"
      if amount.estimated then text = text .. " · Provider estimate" end
      if reading.source == "observed" and amount.observed_at then
        text = text .. " · " .. observation_age(amount.observed_at, now)
      end
      rows[#rows + 1] = row(#rows < first and "Provider session" or "", text, nil, #rows < first and first > 1 and "" or nil)
    end
  end
end

---@param reading ForgeProviderUsage?
---@param provider_status string?
---@param provider string
---@param now integer
---@return table[]
local function overview_rows(reading, provider_status, provider, now)
  local rows = {}
  if provider_status then rows[1] = notice(provider_status) end
  ---@type string?
  local section = "Account limits"
  if not reading then
    if not provider_status then
      rows[#rows + 1] = notice("No account limits reported", section)
    end
    return rows
  end
  local copilot = provider == "copilot"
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
          local available = balance and (balance .. " left")
            or status_label[window.status] or (window.status == "available" and "Available") or nil
          rows[#rows + 1] = row(window.label, available, nil, section)
          section = nil
        end
      end
    end
  end
  if not has_windows then rows[#rows + 1] = notice("No account limits reported", section) end
  local resets = reading.earned_resets
  if resets then append_earned_resets(rows, resets, now) end
  return rows
end

---@param spend ForgeSessionTokenReport?
---@param token_status string?
---@param reading ForgeProviderUsage?
---@param provider_status string?
---@param now integer
---@param breakdown ForgeUsageBreakdown?
---@return table[]
local function session_rows(spend, token_status, reading, provider_status, now, breakdown)
  local rows = {}
  if spend then
    rows[1] = row("Session tokens", "Input", "Output")
    rows[2] = row("Total", token_text(spend.total[1]), token_text(spend.total[2]))
    rows[3] = row("  Main agent", token_text(spend.main[1]), token_text(spend.main[2]))
    rows[4] = row("  Subagents", token_text(spend.subagents[1]), token_text(spend.subagents[2]))
    if breakdown then
      rows[1].columns[4] = "Credits"
      rows[2].columns[4] = credit_text(breakdown.total.credits)
      rows[3].columns[4] = credit_text(breakdown.main.credits)
      rows[4].columns[4] = credit_text(breakdown.subagents.credits)
    end
  elseif token_status then
    rows[1] = notice(token_status, "Session tokens")
  end
  if reading then
    append_provider_session(rows, reading, now, spend and breakdown or nil)
  elseif provider_status then
    rows[#rows + 1] = notice(provider_status, "Provider session")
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

---@class ForgeUsageLiveBinding
---@field state ForgeHarnessPresentationState
---@field refresh_winbar fun()

---@param target { id: string, provider: string, provider_label?: string }
---@param host table
---@param valid fun(): boolean
---@param live? ForgeUsageLiveBinding
---@param saved? ForgeSavedTranscriptView
---@return ForgeProviderUsagePanel
local function open_usage(target, host, valid, live, saved)
  local id, provider = target.id, target.provider
  local state = live and live.state
  local copilot_billing = live ~= nil and provider == "copilot"
  local generation = client.host_get_generation()
  local function matches()
    return client.host_get_generation() == generation and valid()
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
    if state and state.provider_usage_panel == panel then state.provider_usage_panel = nil end
    if saved and saved.provider_usage_panel == panel then saved.provider_usage_panel = nil end
    if timer then timer:stop() timer:close() timer = nil end
  end

  local reading = state and current_reading(state)
  local loading = "Refreshing usage…"
  local status = live and matches() and loading or nil
  local spend
  local token_status = matches() and "Reading session tokens…" or nil
  local breakdowns, billing, failures, requested = {}, {}, {}, {}
  local function current()
    return matches() and (not state or session.selected_harness() == state) and picker.is_open(owner)
  end
  local redraw
  local function request_breakdown(view)
    if requested[view] or not current() then return end
    requested[view] = true
    if view ~= "overview" then
      client.request({ session_id = id, method = "session.usage.breakdown.get", params = { view = view } },
        function(result, failure)
          if not current() then return end
          if failure then
            failures[view] = "Could not read usage breakdown · " .. failure:gsub("%s+", " ")
          elseif type(result) == "table" then
            breakdowns[view] = result
          else
            failures[view] = "No usage breakdown reported"
          end
          redraw()
        end)
    end
    if copilot_billing then
      client.request({ session_id = id, method = "session.active.usage.billing.get", params = { view = view } },
        function(result, failure)
          if not current() or failure or type(result) ~= "table" then return end
          billing[view] = result
          redraw()
        end)
    end
  end
  local function request_session_tokens()
    if requested.session or not current() then return end
    requested.session = true
    client.request({ session_id = id, method = "session.usage.tokens.get" }, function(result, failure)
      if not current() then return end
      if failure then
        token_status = "Could not read token usage · " .. failure:gsub("%s+", " ")
      else
        spend = result
        token_status = nil
      end
      redraw()
    end)
    if copilot_billing then request_breakdown("overview") end
  end
  local function contents()
    local report = reading and reading.value
    local subtitle = provider_name .. (report and report.plan and (" · " .. report.plan) or "")
    local now = os.time()
    local rows = {
      overview_rows(report, status, provider, now),
      session_rows(spend, token_status, report, status, now, billing.overview),
    }
    for _, view in ipairs({ "model", "profile", "token_type" }) do
      rows[#rows + 1] = breakdown_rows(view, with_billing(breakdowns[view], billing[view]), failures[view], copilot_billing)
    end
    return subtitle, rows
  end
  local function picker_spec(subtitle, rows)
    local detail_subtitle = subtitle .. (copilot_billing and " · Tokens and credits in thousands" or " · Tokens in thousands")
    local pages = {
      { id = "overview", title = "Overview", header_title = "Usage", subtitle = subtitle, option_list = rows[1],
        read_only = true, wrap_column = 2, flexible_column = 2 },
      { id = "session", title = "By session", header_title = "Usage", subtitle = detail_subtitle, option_list = rows[2],
        read_only = true, wrap_column = 2, flexible_column = 2, right_aligned_columns = { [4] = true } },
      { id = "model", title = "By model", header_title = "Usage", subtitle = detail_subtitle, option_list = rows[3],
        read_only = true, flexible_column = 1, right_aligned_columns = { [2] = true, [3] = true, [4] = true, [5] = true } },
      { id = "profile", title = "By profile", header_title = "Usage", subtitle = detail_subtitle, option_list = rows[4],
        read_only = true, flexible_column = 1, right_aligned_columns = { [2] = true, [3] = true, [4] = true, [5] = true } },
      { id = "token_type", title = "By token type", header_title = "Usage", subtitle = detail_subtitle, option_list = rows[5],
        read_only = true, flexible_column = 1,
        right_aligned_columns = { [2] = true, [3] = true, [4] = true, [5] = true, [6] = true } },
    }
    if not live then table.remove(pages, 1) end
    return {
      owner = owner,
      host = host,
      size_ratio = 0.3,
      width_ratio = 1,
      placement = "bottom",
      page_navigation = "tabs",
      page_list = pages,
      on_change = function(context)
        local view = context.page.id
        if view == "session" then
          vim.schedule(request_session_tokens)
        elseif view ~= "overview" then
          vim.schedule(function() request_breakdown(view) end)
        end
      end,
      on_dispose = dispose,
    }
  end
  local subtitle, rendered = contents()
  picker.open(picker_spec(subtitle, rendered))
  if state then state.provider_usage_panel = panel end
  if saved then saved.provider_usage_panel = panel end
  if not matches() then return panel end
  redraw = function()
    local title, rows = contents()
    if title == subtitle and vim.deep_equal(rows, rendered) then return end
    subtitle, rendered = title, rows
    picker.update(picker_spec(subtitle, rendered))
  end
  if not live or not state then
    request_session_tokens()
    return panel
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
    live.refresh_winbar()
  end))
  client.request({ session_id = id, method = "session.active.provider.usage.get" }, function(result, failure)
    if not current() then return end
    if failure then
      status = (reading and reading.value and "Stale reading · " or "") .. "Refresh failed · " .. failure:gsub("%s+", " ")
    else
      reading = { matches = matches, value = type(result) == "table" and result or nil }
      state.provider_usage = reading
      status = nil
    end
    redraw()
    live.refresh_winbar()
  end)
  return panel
end

---@param state ForgeHarnessPresentationState
---@param host table
---@param refresh_winbar fun()
function M.open(state, host, refresh_winbar)
  local target = state.session
  if not target then return end
  local id, provider, epoch = target.id, target.provider, state.runtime_epoch
  open_usage(target, host, function()
    return state.session ~= nil and state.session.id == id and state.session.provider == provider
      and state.runtime_epoch == epoch
      and not state.switching_provider and not state.initial_snapshot_pending and not state.host_error
  end, { state = state, refresh_winbar = refresh_winbar })
end

---@param view ForgeSavedTranscriptView
---@param host table
---@param valid fun(): boolean
---@return ForgeProviderUsagePanel
function M.open_saved(view, host, valid)
  return open_usage(view.session, host, valid, nil, view)
end

return M
