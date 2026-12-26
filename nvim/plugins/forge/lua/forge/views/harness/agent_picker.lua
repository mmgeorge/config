local AgentPicker = {}

local agent_catalog = require("forge.views.harness.agent_catalog")
local config = require("forge.infra.config")
local picker = require("forge.views.picker")

local active = nil

---@param state table
---@param selected_id string?
---@return table[]
---@return integer
local function option_list(state, selected_id)
  local result = {
    { id = "main", value = { kind = "main" }, label = "Main", detail = "Parent session", columns = { "Main", "Parent session" } },
  }
  for _, group in ipairs({
    { title = "Running", children = agent_catalog.list(state, true) },
    { title = "Done", children = agent_catalog.list(state, false) },
  }) do
    for _, child in ipairs(group.children) do
      local detail = child.state:sub(1, 1):upper() .. child.state:sub(2)
      result[#result + 1] = {
        id = "child:" .. child.id,
        value = { kind = "child", child = child },
        label = child.nickname,
        detail = detail,
        section = group.title,
        columns = { child.nickname, detail },
      }
    end
  end
  local initial = 1
  for index, entry in ipairs(result) do
    if entry.value.child and entry.value.child.id == selected_id then initial = index end
    entry.key = config.options.picker.session_keys[index]
  end
  return result, initial
end

---@param instance table
---@return table
local function build_spec(instance)
  local state = instance.state_provider()
  if instance.history then
    -- Use the live child state when it also appears in history.
    local children, seen = {}, {}
    for _, source in ipairs({ state.agent or {}, instance.history }) do
      for _, child in ipairs(source.children or {}) do
        if not seen[child.id] then
          seen[child.id] = true
          children[#children + 1] = child
        end
      end
    end
    state = setmetatable({ agent = { children = children } }, { __index = state })
  end
  local entries, initial = option_list(state, state.selected_agent_run_id)
  return {
    owner = "agent",
    host = instance.host,
    page_list = {
      {
        id = "agents",
        title = "Agents",
        column_headers = { "Timeline", "Status" },
        option_list = entries,
        selected_index = initial,
      },
    },
    on_confirm = function(result)
      if active == instance then active = nil end
      instance.on_select(result.option.value.child)
    end,
    on_close = function()
      if active == instance then active = nil end
      if instance.on_close then instance.on_close() end
    end,
  }
end

---@param instance table
local function refresh(instance)
  if active ~= instance or not picker.is_open("agent") then return end
  picker.update(build_spec(instance))
end

---@class ForgeAgentPickerOptions
---@field host table
---@field state_provider fun(): table
---@field on_select fun(child: ForgeChildAgent?)
---@field on_close? fun()

---@param options ForgeAgentPickerOptions
function AgentPicker.open(options)
  local instance = {
    host = options.host,
    state_provider = options.state_provider,
    on_select = options.on_select,
    on_close = options.on_close,
  }
  active = instance
  picker.open(build_spec(instance))
  local state = instance.state_provider()
  local id = state.session and state.session.id
  if id then
    local epoch = state.runtime_epoch
    local client = require("forge.client")
    local generation = client.host_get_generation()
    require("forge.rpc").active.agent_history_list(id, {}, function(history, failure)
      if active ~= instance or not state.session or state.session.id ~= id
        or state.runtime_epoch ~= epoch or client.host_get_generation() ~= generation then return end
      if failure then
        require("forge.infra.notifications").error(failure, "Harness agents")
        return
      end
      instance.history = history
      refresh(instance)
    end)
  end
end

function AgentPicker.refresh()
  if active then refresh(active) end
end

return AgentPicker
