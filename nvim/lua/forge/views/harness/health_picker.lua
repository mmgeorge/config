local client = require("forge.client")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")

---@class ForgeTurnTimings
---@field first_output_ms integer?
---@field first_tool_ms integer?
---@field final_output_ms integer?
---@field tps number?
---@field native_tps number?

---@class ForgeModelTimings
---@field model string?
---@field provider string
---@field thinking string?
---@field service_tier string?
---@field native_timing_supported boolean?
---@field session ForgeTurnTimings
---@field day ForgeTurnTimings
---@field week ForgeTurnTimings
---@field month ForgeTurnTimings?

---@class ForgeHealthRow
---@field id string
---@field label string
---@field section string?
---@field columns string[]

---@class ForgeHealthHost
---@field window_list integer[]
---@field control_win integer

local M = {}

local metrics = {
  { key = "first_output_ms", label = "First output" },
  { key = "first_tool_ms", label = "First tool" },
  { key = "final_output_ms", label = "Final output" },
  { key = "tps", label = "TPS" },
}
local thinking_label = {
  minimal = "Min", low = "Low", medium = "Med", high = "High", xhigh = "XHigh", max = "Max",
}
local tier_label = { fast = "Fast", ultrafast = "Ultrafast" }

---@param ms integer?
---@return string
local function elapsed(ms)
  if not ms then return "—" end
  if ms < 1000 then return ("%d ms"):format(ms) end
  local tenths = math.floor((ms + 50) / 100)
  if tenths < 600 then return ("%.1fs"):format(tenths / 10) end
  return ("%dm %04.1fs"):format(math.floor(tenths / 600), (tenths % 600) / 10)
end

---@param tps number?
---@return string
local function throughput(tps)
  return tps and ("%.0f"):format(tps) or "—"
end

---@param groups ForgeModelTimings[]
---@param native boolean
---@return ForgeHealthRow[]
local function model_rows(groups, native)
  local rows = {}
  local providers_by_model = {}
  for _, group in ipairs(groups) do
    local model = group.model or "Unknown model"
    local provider = providers_by_model[model]
    if provider == nil then providers_by_model[model] = group.provider
    elseif provider ~= group.provider then providers_by_model[model] = false end
  end
  for index, group in ipairs(groups) do
    local model = group.model or "Unknown model"
    local heading = { model }
    if providers_by_model[model] == false then heading[#heading + 1] = group.provider end
    if group.thinking then heading[#heading + 1] = thinking_label[group.thinking] or group.thinking end
    local tier = tier_label[group.service_tier]
    if tier then heading[#heading + 1] = tier end
    local month = group.month or {}
    for metric_index, metric in ipairs(metrics) do
      local key = metric.key
      local format = key == "tps" and throughput or elapsed
      local value_key = native and key == "tps" and "native_tps" or key
      rows[#rows + 1] = {
        id = index .. ":" .. key,
        label = metric.label,
        section = metric_index == 1 and table.concat(heading, " · ") or nil,
        columns = {
          metric.label, format(group.session[value_key]), format(group.day[value_key]),
          format(group.week[value_key]), format(month[value_key]),
        },
      }
    end
  end
  return rows
end

---Open saved timing comparisons for the selected session.
---@param host ForgeHealthHost
---@param session_id string
function M.open(host, session_id)
  local owner = "harness-health"
  local disposed = false
  local function page(id, title, rows, empty)
    return {
      id = id, title = title, subtitle = "Median per turn",
      column_headers = { "", "Session", "Day", "Wk", "Month" },
      option_list = rows,
      empty_text = empty,
      read_only = true,
      show_item_counter = false,
      flexible_column = 1,
      right_aligned_columns = { [2] = true, [3] = true, [4] = true, [5] = true },
    }
  end
  local function spec(pages)
    return {
      owner = owner,
      host = host,
      on_dispose = function() disposed = true end,
      page_navigation = #pages > 1 and "tabs" or nil,
      page_list = pages,
    }
  end
  picker.open(spec({ page("health", "Health", {}, "Loading turn timings…") }))
  client.request({ session_id = session_id, method = "session.performance.get" }, function(groups, failure)
    if disposed or not picker.is_open(owner) then return end
    if failure then
      picker.close(false)
      notifications.error(failure, "Forge Health")
      return
    end
    local native_groups = vim.tbl_filter(function(group) return group.native_timing_supported end, groups)
    local pages = { page("health", #native_groups > 0 and "Estimated" or "Health",
      model_rows(groups, false), "No completed turns") }
    if #native_groups > 0 then
      pages[2] = page("native", "Native", model_rows(native_groups, true), "No native timings")
    end
    picker.update(spec(pages))
  end)
end

return M
