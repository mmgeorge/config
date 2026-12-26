local AgentCatalog = {}

---@class ForgeChildAgent
---@field id string
---@field parent_exchange string Exchange that started the child.
---@field nickname string
---@field state string
---@field created_at_ms integer

local active_state = { starting = true, running = true }

--- Split a label into text and number segments, so `explorer-10` compares as `explorer-` then 10.
---@param label string
---@return (string|integer)[]
local function label_segments(label)
  local segment_list = {}
  for text, digits in label:gmatch("(%D*)(%d*)") do
    if text ~= "" then segment_list[#segment_list + 1] = text end
    if digits ~= "" then segment_list[#segment_list + 1] = tonumber(digits) end
  end
  return segment_list
end

--- Order labels by their number segments as numbers, so `-2` precedes `-10`.
---@param left_label string
---@param right_label string
---@return boolean?
local function label_before(left_label, right_label)
  local left_segments, right_segments = label_segments(left_label), label_segments(right_label)
  for index = 1, math.min(#left_segments, #right_segments) do
    local left, right = left_segments[index], right_segments[index]
    if left ~= right then
      if type(left) ~= type(right) then return type(left) == "number" end
      return left < right
    end
  end
  if #left_segments ~= #right_segments then return #left_segments < #right_segments end
  return nil
end

---@param left ForgeChildAgent
---@param right ForgeChildAgent
---@return boolean
local function child_before(left, right)
  local before = label_before(left.nickname:lower(), right.nickname:lower())
  if before ~= nil then return before end
  if left.created_at_ms ~= right.created_at_ms then
    return (left.created_at_ms or 0) < (right.created_at_ms or 0)
  end
  return left.id < right.id
end

--- List running or finished children in label order.
---@param state table
---@param active boolean
---@return ForgeChildAgent[]
function AgentCatalog.list(state, active)
  local result = vim.tbl_filter(function(child)
    return (active_state[child.state] == true) == active
  end, state.agent and state.agent.children or {})
  table.sort(result, child_before)
  return result
end

---@param state table
---@param id string
---@return ForgeChildAgent?
function AgentCatalog.find(state, id)
  return vim.iter(state.agent and state.agent.children or {}):find(function(child) return child.id == id end)
end

--- Replace the view's child list unless the incoming list was read before the current one.
---
--- The host delivers child lists in `agent_updated` events and inside whole session snapshots,
--- and a late snapshot must not show a settled child as running again. Revisions restart
--- with each host run, so they compare only within one runtime epoch.
---@param state table
---@param agent table
---@return boolean replaced
function AgentCatalog.replace(state, agent)
  local current = state.agent
  if current and type(current.revision) == "number" and type(agent.revision) == "number"
    and current.runtime_epoch == agent.runtime_epoch and agent.revision < current.revision then
    return false
  end
  state.agent = vim.deepcopy(agent)
  return true
end

---@param state table
---@param selector string
---@return ForgeChildAgent? child
---@return string? error_message
function AgentCatalog.resolve(state, selector)
  local position = selector:match("^%d+$") and tonumber(selector)
    or selector:match("^[a-z]$") and selector:byte() - string.byte("a")
  if position then
    local child = AgentCatalog.list(state, true)[position + 1]
    if child then return child end
    return nil, ("No running child agent exists at position %s"):format(selector)
  end

  local child = AgentCatalog.find(state, selector)
  if child then return child end
  local match_list = vim.tbl_filter(function(candidate)
    return candidate.nickname:lower() == selector:lower()
  end, state.agent and state.agent.children or {})
  if #match_list == 1 then return match_list[1] end
  if #match_list > 1 then
    return nil, ("Multiple child agents match %s. Use /agents or a running-agent alias."):format(selector)
  end
  return nil, ("No child agent matches %s"):format(selector)
end

return AgentCatalog
