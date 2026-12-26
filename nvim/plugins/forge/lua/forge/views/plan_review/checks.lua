local control_keys = require("forge.shared.keymaps").controls
local M = {}
local picker = require("forge.views.picker")
local actions = require("forge.shared.keymaps").plan_check_actions

---@class ForgePlanCheckOption
---@field id string
---@field name string
---@field stage string
---@field enabled boolean Whether the plan runs this invocation.
---@field reason string
---@field invocation {check: string, operation: string, select: table}

---List the plan's invocations, leaving out those `removed` accepts.
---@param checks ForgePlanCheckOption[]
---@param removed fun(check: ForgePlanCheckOption, index: integer): boolean
---@return table[]
function M.remaining(checks, removed)
  local invocations = {}
  for index, check in ipairs(checks) do
    if check.enabled and not removed(check, index) then invocations[#invocations + 1] = check.invocation end
  end
  return invocations
end

---Opens the reviewed plan's check choices without editing project defaults.
---@param review table
---@param update fun(invocations: table[], receive: fun(applied: boolean))
function M.open(review, update)
  local owner = "forge-plan-checks:" .. review.owner.document
  local busy, closed = false, false
  local editable = not review.plan.historical_revision and review.plan.state == "awaiting_review"
  local build_spec
  local function toggle(context)
    local check = context.option and context.option.value
    if busy or closed or not editable or not check or review.owner.closed
      or review.plan.state ~= "awaiting_review" or review.plan.historical_revision then return end
    local invocations = M.remaining(review.owner.checks, function(_, index)
      return context.option.id == "invocation:" .. index
    end)
    if not check.enabled then invocations[#invocations + 1] = check.invocation end
    busy = true
    picker.update(build_spec())
    update(invocations, function()
      busy = false
      if not closed and picker.is_open(owner) and not review.owner.closed then picker.update(build_spec()) end
    end)
  end
  build_spec = function()
    local options = {}
    for index, check in ipairs(review.owner.checks) do
      options[#options + 1] = {
        id = "invocation:" .. index, value = check, label = check.name,
        columns = { check.name, check.invocation.operation, check.reason, check.enabled and "Selected" or "Available" },
        detail = check.reason,
      }
    end
    return {
      owner = owner, host = { window_list = { review.win }, control_win = review.win },
      page_list = {{ id = "checks", title = "Plan checks", column_headers = { "Check", "Operation", "Scope", "State" },
        option_list = options, empty_text = "This plan has no configured checks.",
        subtitle = busy and "Saving plan checks…" or (editable and "Changes apply to this plan only." or "Read-only plan") } },
      action_list = {
        { id = "toggle", key = control_keys.enable, desc = actions.invocation, callback = toggle },
      },
      on_confirm = function(result) toggle(result) return false end,
      on_cancel = function() closed = true end,
      on_close = function() closed = true end,
    }
  end
  picker.open(build_spec())
end

return M
